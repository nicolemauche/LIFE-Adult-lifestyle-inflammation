# ============================================================
# LIFE-Adult final reanalysis
# 05 — Primary inflammatory indirect-effect analyses
# 5,000 percentile bootstrap resamples
# Bootstrap p-values use a finite-sample +1 correction to avoid p = 0.
# ============================================================
required_pkgs <- c("dplyr", "openxlsx")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing_pkgs)>0) stop("Install missing packages: ", paste(missing_pkgs, collapse=", "))
library(dplyr); library(openxlsx)
dat <- read.csv("final_analysis_variables_R.csv",stringsAsFactors=FALSE,check.names=FALSE)

covs <- c("age_f","female_f","bmi_f","current_smoking_f","alcohol_f")
B <- 5000
set.seed(1234)

indirect_boot <- function(data,x,m,y,covs,B=5000){
  vars=unique(c(x,m,y,covs)); d=data[complete.cases(data[,vars,drop=FALSE]),vars,drop=FALSE]
  # standardize once within the complete-case sample
  z=as.data.frame(lapply(d,function(v) as.numeric(scale(v))))
  fa=as.formula(paste(m,"~",paste(c(x,covs),collapse=" + ")))
  fb=as.formula(paste(y,"~",paste(c(x,m,covs),collapse=" + ")))
  a=coef(lm(fa,z))[x]; b=coef(lm(fb,z))[m]; ind=a*b
  boot=rep(NA_real_,B); n=nrow(z)
  for(i in seq_len(B)){
    ii=sample.int(n,n,replace=TRUE); zz=z[ii,,drop=FALSE]
    aa=coef(lm(fa,zz))[x]; bb=coef(lm(fb,zz))[m]; boot[i]=aa*bb
  }
  ci=quantile(boot,c(.025,.975),na.rm=TRUE,names=FALSE)
  n_boot=sum(!is.na(boot))
  p_lower=(sum(boot<=0,na.rm=TRUE)+1)/(n_boot+1)
  p_upper=(sum(boot>=0,na.rm=TRUE)+1)/(n_boot+1)
  p=min(1,2*min(p_lower,p_upper))
  data.frame(n=n,a_std=a,b_std=b,indirect_std=ind,CI_low=ci[1],CI_high=ci[2],bootstrap_p=p)
}

spec=data.frame(model_id=c("M1","M2","M3","M4"),x=c("steps","steps","diet","diet"),m=c("log_il6","log_hscrp","log_il6","log_hscrp"),y="ids")
res=bind_rows(lapply(1:nrow(spec),function(i) cbind(spec[i,],indirect_boot(dat,spec$x[i],spec$m[i],spec$y[i],covs,B))))
res$q=p.adjust(res$bootstrap_p,"BH")
print(res,row.names=FALSE)
write.xlsx(res,"05_inflammatory_mediation_R.xlsx",overwrite=TRUE)
cat("\nWritten: 05_inflammatory_mediation_R.xlsx\n")
