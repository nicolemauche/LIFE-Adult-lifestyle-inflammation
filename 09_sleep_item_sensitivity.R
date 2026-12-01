# ============================================================
# 09 — Post hoc sensitivity: PSQI indirect effects with depression
#      outcomes excluding sleep-related items
#   IDS-SR without items I01–I04 (sleep onset, mid-nocturnal,
#   early-morning awakening, hypersomnia); CES-D without item 11
#   (restless sleep). Same conventions as scripts 06/08.
# ============================================================
library(dplyr); library(openxlsx)
dat <- read.csv("final_analysis_variables_R.csv", stringsAsFactors=FALSE, check.names=FALSE)
M2 <- c("age_f","female_f","bmi_f","current_smoking_f","alcohol_f"); B <- 5000
boot_p <- function(boot){n_boot <- sum(!is.na(boot))
  min(1,2*min((sum(boot<=0,na.rm=TRUE)+1)/(n_boot+1),(sum(boot>=0,na.rm=TRUE)+1)/(n_boot+1)))}
indirect_boot <- function(data,x,m,y,covs,B=5000){
  v <- unique(c(x,m,y,covs)); d <- data[complete.cases(data[,v,drop=FALSE]),v,drop=FALSE]
  z <- as.data.frame(lapply(d,function(q) as.numeric(scale(q))))
  fa <- as.formula(paste(m,"~",paste(c(x,covs),collapse=" + "))); fb <- as.formula(paste(y,"~",paste(c(x,m,covs),collapse=" + ")))
  a <- coef(lm(fa,z))[x]; b <- coef(lm(fb,z))[m]; boot <- rep(NA_real_,B); n <- nrow(z)
  for(i in seq_len(B)){ii <- sample.int(n,n,TRUE); zz <- z[ii,,drop=FALSE]; boot[i] <- coef(lm(fa,zz))[x]*coef(lm(fb,zz))[m]}
  ci <- quantile(boot,c(.025,.975),na.rm=TRUE,names=FALSE)
  data.frame(n=n,a_std=a,b_std=b,indirect_std=a*b,CI_low=ci[1],CI_high=ci[2],bootstrap_p=boot_p(boot))}
raw <- readxl::read_excel("PV0906_datajoin_adult.xlsx", col_types="text") %>% mutate(ROW_ID_ORIGINAL=row_number())
num <- function(x) suppressWarnings(as.numeric(gsub(",",".",x)))
# IDS-SR without sleep items
g <- function(x){z <- num(x); z[!(z %in% 0:3)] <- NA; z}
it <- as.data.frame(lapply(raw[,grep("^IDS_I",names(raw))], g))
single <- c(sprintf("IDS_I%02d",c(5:8,10,15:30)),"IDS_I09A")
rmx <- function(a,b){o <- pmax(a,b,na.rm=TRUE); o[is.na(a)&is.na(b)] <- NA; o}
sleep <- it[,sprintf("IDS_I%02d",1:4)]
others <- cbind(it[,single], app=rmx(it$IDS_I11,it$IDS_I12), wt=rmx(it$IDS_I13,it$IDS_I14))
ids_ns <- ifelse(complete.cases(cbind(sleep,others)), rowSums(others), NA)
# CES-D without item 11 (restless sleep)
c11 <- num(raw$CES_D_11)
add <- data.frame(ROW_ID_ORIGINAL=raw$ROW_ID_ORIGINAL, ids_nosleep=ids_ns, cesd_item11=c11)
dat2 <- left_join(dat, add, by="ROW_ID_ORIGINAL") %>% mutate(cesd_nosleep = ifelse(is.na(cesd), NA, cesd - cesd_item11))
stopifnot(sum(!is.na(dat2$ids_nosleep))==sum(!is.na(dat2$ids)), sum(!is.na(dat2$cesd_nosleep))==sum(!is.na(dat2$cesd)))
set.seed(1234)
spec <- data.frame(model_id=paste0("NS",1:4), x=c("steps","diet","steps","diet"), y=c("ids_nosleep","ids_nosleep","cesd_nosleep","cesd_nosleep"))
res <- bind_rows(lapply(1:4,function(i) cbind(spec[i,], m="psqi_f", indirect_boot(dat2,spec$x[i],"psqi_f",spec$y[i],M2,B))))
# one BH family of four tests, matching the primary PSQI indirect-effect family (script 06)
res$q <- p.adjust(res$bootstrap_p,"BH")
desc <- data.frame(variable=c("ids","ids_nosleep","cesd","cesd_nosleep"),
  n=sapply(c("ids","ids_nosleep","cesd","cesd_nosleep"),function(v) sum(!is.na(dat2[[v]]))),
  mean=sapply(c("ids","ids_nosleep","cesd","cesd_nosleep"),function(v) mean(dat2[[v]],na.rm=TRUE)),
  sd=sapply(c("ids","ids_nosleep","cesd","cesd_nosleep"),function(v) sd(dat2[[v]],na.rm=TRUE)))
write.xlsx(list(SleepItem_PSQI_indirect=res, Descriptives=desc),"09_sleep_item_sensitivity_R.xlsx",overwrite=TRUE)
print(res); print(desc)
