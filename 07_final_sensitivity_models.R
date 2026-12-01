# ============================================================
# LIFE-Adult final reanalysis
# 07 — Final sensitivity models
# - strict PSQI (direct + indirect)
# - exclude raw sleep efficiency >100%
# - hsCRP <=10 mg/L (direct + selected indirect)
# - IL-6 stored <1.5 boundary rather than boundary/sqrt(2)
# - >=5 evaluable step days: selected indirect effects
# ============================================================
required_pkgs <- c("dplyr", "openxlsx")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing_pkgs)>0) stop("Install missing packages: ", paste(missing_pkgs, collapse=", "))
library(dplyr); library(openxlsx)
dat=read.csv("final_analysis_variables_R.csv",stringsAsFactors=FALSE,check.names=FALSE)

fit_one=function(data,outcome,predictor,covars){
  v=unique(c(outcome,predictor,covars)); d=data[complete.cases(data[,v,drop=FALSE]),v,drop=FALSE]
  f=as.formula(paste(outcome,"~",paste(c(predictor,covars),collapse=" + "))); m=lm(f,d)
  z=as.data.frame(lapply(d,function(q)as.numeric(scale(q)))); mz=lm(f,z)
  co=summary(m)$coef[predictor,]; ci=confint(m,predictor)
  data.frame(n=nrow(d),B=co[1],CI_low=ci[1],CI_high=ci[2],Beta=coef(mz)[predictor],p=co[4])
}

indirect_boot <- function(data,x,m,y,covs,B=5000){
  v=unique(c(x,m,y,covs)); d=data[complete.cases(data[,v,drop=FALSE]),v,drop=FALSE]
  z=as.data.frame(lapply(d,function(q) as.numeric(scale(q))))
  fa=as.formula(paste(m,"~",paste(c(x,covs),collapse=" + ")))
  fb=as.formula(paste(y,"~",paste(c(x,m,covs),collapse=" + ")))
  a=coef(lm(fa,z))[x]; b=coef(lm(fb,z))[m]; ind=a*b
  boot=rep(NA_real_,B); n=nrow(z)
  for(i in seq_len(B)){
    ii=sample.int(n,n,replace=TRUE); zz=z[ii,,drop=FALSE]
    boot[i]=coef(lm(fa,zz))[x]*coef(lm(fb,zz))[m]
  }
  ci=quantile(boot,c(.025,.975),na.rm=TRUE,names=FALSE)
  # Two-sided empirical bootstrap p-value with +1 correction.
  # This prevents impossible p = 0 when no bootstrap draw crosses zero.
  n_boot=sum(!is.na(boot))
  p_lower=(sum(boot<=0,na.rm=TRUE)+1)/(n_boot+1)
  p_upper=(sum(boot>=0,na.rm=TRUE)+1)/(n_boot+1)
  p=min(1,2*min(p_lower,p_upper))
  data.frame(n=n,indirect_std=ind,CI_low=ci[1],CI_high=ci[2],bootstrap_p=p)
}

M2=c("age_f","female_f","bmi_f","current_smoking_f","alcohol_f")
M3=c(M2,"psqi_f"); M3s=c(M2,"psqi_strict_f")
prim=data.frame(model_id=paste0("P",1:8),outcome=c("ids","ids","log_il6","log_hscrp","log_il6","log_hscrp","ids","ids"),predictor=c("steps","diet","steps","steps","diet","diet","log_il6","log_hscrp"))

# 1) Strict PSQI direct M3 sensitivity
strict=bind_rows(lapply(1:nrow(prim),function(i)cbind(prim[i,],fit_one(dat,prim$outcome[i],prim$predictor[i],M3s))))
# No separate multiplicity correction is applied to the strict-PSQI direct
# sensitivity models; report their nominal p-values. Primary BH-FDR correction
# is defined for the primary M2 hypothesis families in script 03.

# 2) Exclude raw sleep efficiency >100%, M3
noeff=dat[is.na(dat$sleep_eff_gt100) | dat$sleep_eff_gt100==FALSE,]
noeff_res=bind_rows(lapply(1:nrow(prim),function(i)cbind(prim[i,],fit_one(noeff,prim$outcome[i],prim$predictor[i],M3))))
noeff_res$q=p.adjust(noeff_res$p,"BH")

# 3) hsCRP <=10 mg/L, M2/M3 direct paths
h10=dat[!is.na(dat$hscrp_final) & dat$hscrp_final<=10,]
hspec=data.frame(model_id=c("P4","P6","P8","C4"),outcome=c("log_hscrp","log_hscrp","ids","cesd"),predictor=c("steps","diet","log_hscrp","log_hscrp"))
hres=bind_rows(lapply(1:nrow(hspec),function(i)bind_rows(lapply(c("M2","M3"),function(mm)cbind(hspec[i,],Model=mm,fit_one(h10,hspec$outcome[i],hspec$predictor[i],get(mm)))))))

# 4) IL-6 boundary-value sensitivity, M2/M3 direct paths
ispec=data.frame(model_id=c("P3","P5","P7","C3"),outcome=c("log_il6_alt","log_il6_alt","ids","cesd"),predictor=c("steps","diet","log_il6_alt","log_il6_alt"))
ires=bind_rows(lapply(1:nrow(ispec),function(i)bind_rows(lapply(c("M2","M3"),function(mm)cbind(ispec[i,],Model=mm,fit_one(dat,ispec$outcome[i],ispec$predictor[i],get(mm)))))))

# Bootstrap sensitivities. Keep one global seed and sequential draws for reproducibility.
set.seed(1234); B=5000

# 5) Strict PSQI indirect effects
sspec=data.frame(model_id=c("SS1","SS2","SS3","SS4"),x=c("steps","diet","steps","diet"),m="psqi_strict_f",y=c("ids","ids","cesd","cesd"))
strict_med=bind_rows(lapply(1:nrow(sspec),function(i)cbind(sspec[i,],indirect_boot(dat,sspec$x[i],sspec$m[i],sspec$y[i],M2,B))))
strict_med$q=p.adjust(strict_med$bootstrap_p,"BH")

# 6) >=5 evaluable day selected indirect effects
s5spec=data.frame(model_id=c("S5M1","S5M2","S5SM1","S5SM2"),x="steps_1000_5d",m=c("log_il6","log_hscrp","psqi_f","psqi_f"),y=c("ids","ids","ids","cesd"))
steps5_med=bind_rows(lapply(1:nrow(s5spec),function(i)cbind(s5spec[i,],indirect_boot(dat,s5spec$x[i],s5spec$m[i],s5spec$y[i],M2,B))))

# 7) hsCRP <=10 selected inflammatory indirect effects
hmspec=data.frame(model_id=c("HSM1","HSM2"),x=c("steps","diet"),m="log_hscrp",y="ids")
h10_med=bind_rows(lapply(1:nrow(hmspec),function(i)cbind(hmspec[i,],indirect_boot(h10,hmspec$x[i],"log_hscrp","ids",M2,B))))

# 8) IL-6 stored boundary selected inflammatory indirect effects
imspec=data.frame(model_id=c("IL6A1","IL6A2"),x=c("steps","diet"),m="log_il6_alt",y="ids")
il6_med=bind_rows(lapply(1:nrow(imspec),function(i)cbind(imspec[i,],indirect_boot(dat,imspec$x[i],"log_il6_alt","ids",M2,B))))

write.xlsx(list(
  Strict_PSQI_direct=strict,
  Strict_PSQI_indirect=strict_med,
  Exclude_Eff_GT100=noeff_res,
  hsCRP_le10_direct=hres,
  hsCRP_le10_indirect=h10_med,
  IL6_boundary_direct=ires,
  IL6_boundary_indirect=il6_med,
  Steps5d_indirect=steps5_med
),"07_final_sensitivity_models_R.xlsx",overwrite=TRUE)

cat("\nStrict PSQI direct models (nominal p-values; no separate FDR family):\n"); print(strict,row.names=FALSE)
cat("\nStrict PSQI indirect models:\n"); print(strict_med,row.names=FALSE)
cat("\nWritten: 07_final_sensitivity_models_R.xlsx\n")
