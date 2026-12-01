# ============================================================
# LIFE-Adult final reanalysis
# 06 — Exploratory PSQI mediation, moderation, moderated mediation
# Bootstrap p-values use a finite-sample +1 correction to avoid p = 0.
# ============================================================
required_pkgs <- c("dplyr", "openxlsx")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing_pkgs)>0) stop("Install missing packages: ", paste(missing_pkgs, collapse=", "))
library(dplyr); library(openxlsx)
dat <- read.csv("final_analysis_variables_R.csv",stringsAsFactors=FALSE,check.names=FALSE)
covs=c("age_f","female_f","bmi_f","current_smoking_f","alcohol_f")
B=5000

indirect_boot <- function(data,x,m,y,covs,B=5000){
 v=unique(c(x,m,y,covs)); d=data[complete.cases(data[,v,drop=FALSE]),v,drop=FALSE]
 z=as.data.frame(lapply(d,function(q) as.numeric(scale(q))))
 fa=as.formula(paste(m,"~",paste(c(x,covs),collapse=" + "))); fb=as.formula(paste(y,"~",paste(c(x,m,covs),collapse=" + ")))
 a=coef(lm(fa,z))[x]; b=coef(lm(fb,z))[m]; ind=a*b; boot=rep(NA_real_,B); n=nrow(z)
 for(i in seq_len(B)){ii=sample.int(n,n,TRUE); zz=z[ii,,drop=FALSE]; boot[i]=coef(lm(fa,zz))[x]*coef(lm(fb,zz))[m]}
 ci=quantile(boot,c(.025,.975),na.rm=TRUE,names=FALSE)
 n_boot=sum(!is.na(boot)); p_lower=(sum(boot<=0,na.rm=TRUE)+1)/(n_boot+1); p_upper=(sum(boot>=0,na.rm=TRUE)+1)/(n_boot+1)
 p=min(1,2*min(p_lower,p_upper))
 data.frame(n=n,a_std=a,b_std=b,indirect_std=ind,CI_low=ci[1],CI_high=ci[2],bootstrap_p=p)
}

moderation <- function(data,x,w,y,covs){
 v=unique(c(x,w,y,covs)); d=data[complete.cases(data[,v,drop=FALSE]),v,drop=FALSE]
 z=as.data.frame(lapply(d,function(q) as.numeric(scale(q)))); z$XW=z[[x]]*z[[w]]
 f=as.formula(paste(y,"~",paste(c(x,w,"XW",covs),collapse=" + "))); m=lm(f,z); co=summary(m)$coef["XW",]; ci=confint(m,"XW")
 data.frame(n=nrow(z),interaction=co[1],SE=co[2],CI_low=ci[1],CI_high=ci[2],p=co[4])
}

modmed_boot <- function(data,x,m,w,y,covs,B=5000){
 v=unique(c(x,m,w,y,covs)); d=data[complete.cases(data[,v,drop=FALSE]),v,drop=FALSE]
 z=as.data.frame(lapply(d,function(q) as.numeric(scale(q)))); z$MW=z[[m]]*z[[w]]
 fa=as.formula(paste(m,"~",paste(c(x,covs),collapse=" + "))); fb=as.formula(paste(y,"~",paste(c(x,m,w,"MW",covs),collapse=" + ")))
 a=coef(lm(fa,z))[x]; ix=coef(lm(fb,z))["MW"]; index=a*ix; boot=rep(NA_real_,B); n=nrow(z)
 for(i in seq_len(B)){ii=sample.int(n,n,TRUE); zz=z[ii,,drop=FALSE]; aa=coef(lm(fa,zz))[x]; bb=coef(lm(fb,zz))["MW"]; boot[i]=aa*bb}
 ci=quantile(boot,c(.025,.975),na.rm=TRUE,names=FALSE)
 n_boot=sum(!is.na(boot)); p_lower=(sum(boot<=0,na.rm=TRUE)+1)/(n_boot+1); p_upper=(sum(boot>=0,na.rm=TRUE)+1)/(n_boot+1)
 p=min(1,2*min(p_lower,p_upper))
 data.frame(n=n,a_std=a,MxPSQI=ix,index=index,CI_low=ci[1],CI_high=ci[2],bootstrap_p=p)
}

set.seed(1234)
medspec=data.frame(model_id=c("S1","S2","S3","S4"),x=c("steps","diet","steps","diet"),m="psqi_f",y=c("ids","ids","cesd","cesd"))
med=bind_rows(lapply(1:nrow(medspec),function(i)cbind(medspec[i,],indirect_boot(dat,medspec$x[i],"psqi_f",medspec$y[i],covs,B))))
med$q=p.adjust(med$bootstrap_p,"BH")

modspec=expand.grid(x=c("steps","diet","log_il6","log_hscrp"),y=c("ids","cesd"),stringsAsFactors=FALSE)
modspec$model_id=paste0("B",seq_len(nrow(modspec)))
mod=bind_rows(lapply(1:nrow(modspec),function(i)cbind(modspec[i,],moderation(dat,modspec$x[i],"psqi_f",modspec$y[i],covs))))
mod$q=p.adjust(mod$p,"BH")

mmspec=expand.grid(x=c("steps","diet"),m=c("log_il6","log_hscrp"),y=c("ids","cesd"),stringsAsFactors=FALSE)
mmspec$model_id=paste0("MM",seq_len(nrow(mmspec)))
mm=bind_rows(lapply(1:nrow(mmspec),function(i)cbind(mmspec[i,],modmed_boot(dat,mmspec$x[i],mmspec$m[i],"psqi_f",mmspec$y[i],covs,B))))
mm$q=p.adjust(mm$bootstrap_p,"BH")

write.xlsx(list(PSQI_Mediation=med,PSQI_Moderation=mod,PSQI_Moderated_Mediation=mm),"06_PSQI_exploratory_R.xlsx",overwrite=TRUE)
cat("\nPSQI mediation:\n"); print(med,row.names=FALSE)
cat("\nLowest moderation q:",min(mod$q,na.rm=TRUE),"\n")
cat("Lowest moderated-mediation q:",min(mm$q,na.rm=TRUE),"\n")
cat("Written: 06_PSQI_exploratory_R.xlsx\n")
