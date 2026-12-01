# ============================================================
# LIFE-Adult final reanalysis
# 08 — Addendum: values required by the manuscript tables that are
#      not produced by scripts 03–07
#   A) Same-sample Model 2 (restricted to Model 3 / PSQI complete cases)
#      with B, 95% CI, beta, p  -> Supplementary Tables S1 and S2
#   B) LIFE-ES inflammatory indirect effects -> Table S3, Panel B
#   C) Strict-PSQI moderation and moderated mediation -> Table S5, Panel C
#   D) Correlations reported in the Table S3 note
#   (The sleep-item sensitivity analysis for Table S5, Panel E, is
#    implemented in script 09.)
# Uses the same estimation functions and conventions as scripts 03–07.
# ============================================================
required_pkgs <- c("dplyr", "openxlsx")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing_pkgs)>0) stop("Install missing packages: ", paste(missing_pkgs, collapse=", "))
library(dplyr); library(openxlsx)
dat <- read.csv("final_analysis_variables_R.csv", stringsAsFactors=FALSE, check.names=FALSE)

M1 <- c("age_f","female_f")
M2 <- c("age_f","female_f","bmi_f","current_smoking_f","alcohol_f")
M3 <- c(M2,"psqi_f"); M3s <- c(M2,"psqi_strict_f")
B <- 5000

fit_one <- function(data,outcome,predictor,covars){
  v <- unique(c(outcome,predictor,covars)); d <- data[complete.cases(data[,v,drop=FALSE]),v,drop=FALSE]
  f <- as.formula(paste(outcome,"~",paste(c(predictor,covars),collapse=" + "))); m <- lm(f,d)
  z <- as.data.frame(lapply(d,function(q) as.numeric(scale(q)))); mz <- lm(f,z)
  co <- summary(m)$coef[predictor,]; ci <- confint(m,predictor)
  data.frame(n=nrow(d),B=co[1],SE=co[2],CI_low=ci[1],CI_high=ci[2],Beta=coef(mz)[predictor],p=co[4])
}
boot_p <- function(boot){
  n_boot <- sum(!is.na(boot))
  p_lower <- (sum(boot<=0,na.rm=TRUE)+1)/(n_boot+1); p_upper <- (sum(boot>=0,na.rm=TRUE)+1)/(n_boot+1)
  min(1,2*min(p_lower,p_upper))
}
indirect_boot <- function(data,x,m,y,covs,B=5000){
  v <- unique(c(x,m,y,covs)); d <- data[complete.cases(data[,v,drop=FALSE]),v,drop=FALSE]
  z <- as.data.frame(lapply(d,function(q) as.numeric(scale(q))))
  fa <- as.formula(paste(m,"~",paste(c(x,covs),collapse=" + "))); fb <- as.formula(paste(y,"~",paste(c(x,m,covs),collapse=" + ")))
  a <- coef(lm(fa,z))[x]; b <- coef(lm(fb,z))[m]; boot <- rep(NA_real_,B); n <- nrow(z)
  for(i in seq_len(B)){ii <- sample.int(n,n,TRUE); zz <- z[ii,,drop=FALSE]; boot[i] <- coef(lm(fa,zz))[x]*coef(lm(fb,zz))[m]}
  ci <- quantile(boot,c(.025,.975),na.rm=TRUE,names=FALSE)
  data.frame(n=n,a_std=a,b_std=b,indirect_std=a*b,CI_low=ci[1],CI_high=ci[2],bootstrap_p=boot_p(boot))
}
moderation <- function(data,x,w,y,covs){
  v <- unique(c(x,w,y,covs)); d <- data[complete.cases(data[,v,drop=FALSE]),v,drop=FALSE]
  z <- as.data.frame(lapply(d,function(q) as.numeric(scale(q)))); z$XW <- z[[x]]*z[[w]]
  f <- as.formula(paste(y,"~",paste(c(x,w,"XW",covs),collapse=" + "))); m <- lm(f,z); co <- summary(m)$coef["XW",]; ci <- confint(m,"XW")
  data.frame(n=nrow(z),interaction=co[1],SE=co[2],CI_low=ci[1],CI_high=ci[2],p=co[4])
}
modmed_boot <- function(data,x,m,w,y,covs,B=5000){
  v <- unique(c(x,m,w,y,covs)); d <- data[complete.cases(data[,v,drop=FALSE]),v,drop=FALSE]
  z <- as.data.frame(lapply(d,function(q) as.numeric(scale(q)))); z$MW <- z[[m]]*z[[w]]
  fa <- as.formula(paste(m,"~",paste(c(x,covs),collapse=" + "))); fb <- as.formula(paste(y,"~",paste(c(x,m,w,"MW",covs),collapse=" + ")))
  a <- coef(lm(fa,z))[x]; ix <- coef(lm(fb,z))["MW"]; boot <- rep(NA_real_,B); n <- nrow(z)
  for(i in seq_len(B)){ii <- sample.int(n,n,TRUE); zz <- z[ii,,drop=FALSE]; boot[i] <- coef(lm(fa,zz))[x]*coef(lm(fb,zz))["MW"]}
  ci <- quantile(boot,c(.025,.975),na.rm=TRUE,names=FALSE)
  data.frame(n=n,a_std=a,MxPSQI=ix,index=a*ix,CI_low=ci[1],CI_high=ci[2],bootstrap_p=boot_p(boot))
}

# ---------- A) same-sample Model 2 with full coefficients ----------
prim <- data.frame(model_id=c(paste0("P",1:8),paste0("C",1:4)),
  outcome=c("ids","ids","log_il6","log_hscrp","log_il6","log_hscrp","ids","ids","cesd","cesd","cesd","cesd"),
  predictor=c("steps","diet","steps","steps","diet","diet","log_il6","log_hscrp","steps","diet","log_il6","log_hscrp"))
same <- bind_rows(lapply(seq_len(nrow(prim)), function(i){
  v3 <- unique(c(prim$outcome[i],prim$predictor[i],M3))
  d3 <- dat[complete.cases(dat[,v3,drop=FALSE]),,drop=FALSE]
  bind_rows(
    cbind(prim[i,],Model="M1",fit_one(dat,prim$outcome[i],prim$predictor[i],M1)),
    cbind(prim[i,],Model="M2",fit_one(dat,prim$outcome[i],prim$predictor[i],M2)),
    cbind(prim[i,],Model="M2_PSQI_subsample",fit_one(d3,prim$outcome[i],prim$predictor[i],M2)),
    cbind(prim[i,],Model="M3",fit_one(dat,prim$outcome[i],prim$predictor[i],M3)))
}))
# sanity: restricted M2 and M3 must have identical n
chk <- same %>% filter(Model %in% c("M2_PSQI_subsample","M3")) %>% group_by(model_id) %>% summarise(k=n_distinct(n))
if (any(chk$k!=1)) stop("Restricted M2 and M3 samples differ")

# ---------- B) LIFE-ES inflammatory indirect effects ----------
set.seed(1234)
le_spec <- data.frame(model_id=c("LEM1","LEM2"),x="life_es",m=c("log_il6","log_hscrp"),y="ids")
le_med <- bind_rows(lapply(1:nrow(le_spec),function(i) cbind(le_spec[i,],indirect_boot(dat,"life_es",le_spec$m[i],"ids",M2,B))))

# ---------- C) strict-PSQI moderation and moderated mediation ----------
modspec <- expand.grid(x=c("steps","diet","log_il6","log_hscrp"),y=c("ids","cesd"),stringsAsFactors=FALSE)
modspec$model_id <- paste0("SB",seq_len(nrow(modspec)))
smod <- bind_rows(lapply(1:nrow(modspec),function(i)cbind(modspec[i,],moderation(dat,modspec$x[i],"psqi_strict_f",modspec$y[i],M2))))
smod$q <- p.adjust(smod$p,"BH")
set.seed(1234)
mmspec <- expand.grid(x=c("steps","diet"),m=c("log_il6","log_hscrp"),y=c("ids","cesd"),stringsAsFactors=FALSE)
mmspec$model_id <- paste0("SMM",seq_len(nrow(mmspec)))
smm <- bind_rows(lapply(1:nrow(mmspec),function(i)cbind(mmspec[i,],modmed_boot(dat,mmspec$x[i],mmspec$m[i],"psqi_strict_f",mmspec$y[i],M2,B))))
smm$q <- p.adjust(smm$bootstrap_p,"BH")

# ---------- D) correlations for Table S3 note ----------
cc <- function(a,b){ok <- complete.cases(dat[,c(a,b)]); data.frame(var1=a,var2=b,n=sum(ok),r=cor(dat[ok,a],dat[ok,b]))}
cors <- bind_rows(cc("diet","life_es"), cc("steps","steps_1000_5d"))

out <- list(SameSample_full=same, LIFE_ES_indirect=le_med, StrictPSQI_Moderation=smod,
            StrictPSQI_ModMed=smm, Correlations_S3=cors)
write.xlsx(out,"08_manuscript_addendum_R.xlsx",overwrite=TRUE)
cat("Lowest strict moderation q:",min(smod$q),"| lowest strict moderated-mediation q:",min(smm$q),"\n")
cat("Written: 08_manuscript_addendum_R.xlsx\n")
