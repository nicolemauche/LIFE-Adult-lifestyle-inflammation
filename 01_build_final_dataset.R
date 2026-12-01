# ============================================================
# LIFE-Adult final reanalysis
# 01 — Build final person-level analysis dataset
# Final rules agreed 2026-10-04
# ============================================================

required_pkgs <- c("readxl", "dplyr", "tidyr", "openxlsx")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Please install missing packages first: ", paste(missing_pkgs, collapse = ", "))
}

library(readxl)
library(dplyr)
library(tidyr)
library(openxlsx)

# ---------- file helper ----------
pick_file <- function(candidates) {
  hit <- candidates[file.exists(candidates)]
  if (length(hit) == 0) stop("None of these files was found: ", paste(candidates, collapse = ", "))
  hit[1]
}

raw_file <- pick_file(c("PV0906_datajoin_adult.xlsx", "PV0906_datajoin_adult(1).xlsx"))
alcohol_file <- pick_file(c("PV0906_D00120_NODUP_final.csv"))
actometry_file <- pick_file(c("20260812_PV906_T01408.csv"))

out_csv  <- "final_analysis_variables_R.csv"
out_xlsx <- "01_final_analysis_variables_R.xlsx"

cat("Using raw file:      ", raw_file, "\n")
cat("Using alcohol file:  ", alcohol_file, "\n")
cat("Using actometry file:", actometry_file, "\n\n")

# ---------- helpers ----------
to_num <- function(x) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

valid_range <- function(x, lo = -Inf, hi = Inf) {
  z <- to_num(x)
  z[z < lo | z > hi] <- NA_real_
  z
}

ordinal_0_3_from_1_4 <- function(x) {
  z <- to_num(x) - 1
  z[!(z %in% 0:3)] <- NA_real_
  z
}

ids_0_3 <- function(x) {
  z <- to_num(x)
  z[!(z %in% 0:3)] <- NA_real_
  z
}

row_max_na <- function(a, b) {
  out <- pmax(a, b, na.rm = TRUE)
  out[is.na(a) & is.na(b)] <- NA_real_
  out
}

ffq_invert <- function(x) {
  z <- to_num(x)
  ifelse(z %in% 1:7, 8 - z, NA_real_)
}

parse_time_to_hours <- function(x) {
  x <- trimws(as.character(x)); x[x == ""] <- NA_character_
  out <- rep(NA_real_, length(x))
  for (i in seq_along(x)) {
    xi <- x[i]
    if (is.na(xi)) next
    if (grepl("[0-9]{1,2}:[0-9]{2}", xi)) {
      m <- regmatches(xi, regexpr("[0-9]{1,2}:[0-9]{2}(:[0-9]{2})?", xi))
      p <- strsplit(m, ":")[[1]]
      hh <- suppressWarnings(as.numeric(p[1])); mm <- suppressWarnings(as.numeric(p[2]))
      ss <- if (length(p) >= 3) suppressWarnings(as.numeric(p[3])) else 0
      if (!is.na(hh) && !is.na(mm)) out[i] <- hh + mm/60 + ss/3600
      next
    }
    xi_num <- suppressWarnings(as.numeric(gsub(",", ".", xi, fixed = TRUE)))
    if (!is.na(xi_num)) {
      if (xi_num >= 0 && xi_num < 1) out[i] <- xi_num * 24
      else if (xi_num >= 1 && xi_num <= 24) out[i] <- xi_num
      else if (xi_num > 24) out[i] <- (xi_num %% 1) * 24
    }
  }
  out[out < 0 | out >= 24] <- NA_real_
  out
}

hours_in_bed <- function(bed, wake) {
  z <- wake - bed
  z[!is.na(z) & z <= 0] <- z[!is.na(z) & z <= 0] + 24
  z[z <= 0 | z > 24] <- NA_real_
  z
}

score_latency_minutes <- function(x) {
  z <- to_num(x)
  case_when(
    is.na(z) ~ NA_real_, z <= 15 ~ 0, z <= 30 ~ 1,
    z <= 60 ~ 2, z > 60 ~ 3, TRUE ~ NA_real_)
}
score_latency_component <- function(z) {
  case_when(is.na(z) ~ NA_real_, z == 0 ~ 0, z <= 2 ~ 1, z <= 4 ~ 2, z <= 6 ~ 3, TRUE ~ NA_real_)
}
score_sleep_duration <- function(x) {
  z <- to_num(x)
  case_when(is.na(z) ~ NA_real_, z > 7 ~ 0, z >= 6 ~ 1, z >= 5 ~ 2, z < 5 ~ 3, TRUE ~ NA_real_)
}
score_efficiency <- function(z) {
  case_when(is.na(z) ~ NA_real_, z >= 85 ~ 0, z >= 75 ~ 1, z >= 65 ~ 2, z < 65 ~ 3, TRUE ~ NA_real_)
}
score_disturbance <- function(z) {
  case_when(is.na(z) ~ NA_real_, z == 0 ~ 0, z <= 9 ~ 1, z <= 18 ~ 2, z <= 27 ~ 3, TRUE ~ NA_real_)
}
score_daytime <- function(z) {
  case_when(is.na(z) ~ NA_real_, z == 0 ~ 0, z <= 2 ~ 1, z <= 4 ~ 2, z <= 6 ~ 3, TRUE ~ NA_real_)
}

lab_primary <- function(value, flag, marker_name) {
  v <- to_num(value); f <- to_num(flag)
  unsupported <- sort(unique(f[f %in% c(2,5,6,7)]))
  if (length(unsupported) > 0) {
    warning(marker_name, ": unsupported flags present and set to NA: ", paste(unsupported, collapse = ", "))
  }
  out <- rep(NA_real_, length(v))
  # Use integer indices because f contains NA values; logical replacement
  # with NA indices can trigger "NAs are not allowed in subscripted assignments".
  idx_equal <- which(!is.na(f) & f == 1)
  idx_below <- which(!is.na(f) & f == 0)
  out[idx_equal] <- v[idx_equal]
  out[idx_below] <- v[idx_below] / sqrt(2)
  # 3,4,8 and unsupported flags remain NA
  out[!is.na(out) & out <= 0] <- NA_real_
  out
}

lab_boundary_sensitivity <- function(value, flag) {
  v <- to_num(value); f <- to_num(flag)
  out <- rep(NA_real_, length(v))
  out[f %in% c(0,1)] <- v[f %in% c(0,1)]
  out[!is.na(out) & out <= 0] <- NA_real_
  out
}

# ---------- read raw ----------
raw <- read_excel(raw_file, .name_repair = "unique", col_types = "text") %>%
  mutate(ROW_ID_ORIGINAL = row_number(), SIC = as.character(SIC), SGROUP = as.character(SGROUP))
cat("Raw rows:", nrow(raw), " | unique SIC:", n_distinct(raw$SIC), "\n")

# ---------- IDS-SR ----------
ids_items <- c(
  "IDS_I01","IDS_I02","IDS_I03","IDS_I04","IDS_I05","IDS_I06","IDS_I07","IDS_I08",
  "IDS_I09A","IDS_I09B","IDS_I10","IDS_I11","IDS_I12","IDS_I13","IDS_I14","IDS_I15",
  "IDS_I16","IDS_I17","IDS_I18","IDS_I19","IDS_I20","IDS_I21","IDS_I22","IDS_I23",
  "IDS_I24","IDS_I25","IDS_I26","IDS_I27","IDS_I28","IDS_I29","IDS_I30")
if (length(setdiff(ids_items, names(raw))) > 0) stop("Missing IDS items: ", paste(setdiff(ids_items, names(raw)), collapse=", "))

single_ids <- c("IDS_I01","IDS_I02","IDS_I03","IDS_I04","IDS_I05","IDS_I06","IDS_I07","IDS_I08",
                "IDS_I09A","IDS_I10","IDS_I15","IDS_I16","IDS_I17","IDS_I18","IDS_I19","IDS_I20",
                "IDS_I21","IDS_I22","IDS_I23","IDS_I24","IDS_I25","IDS_I26","IDS_I27","IDS_I28",
                "IDS_I29","IDS_I30")

ids_dat <- raw %>%
  select(ROW_ID_ORIGINAL, all_of(ids_items)) %>%
  mutate(across(all_of(ids_items), ids_0_3)) %>%
  mutate(
    IDS_APPETITE = row_max_na(IDS_I11, IDS_I12),
    IDS_WEIGHT = row_max_na(IDS_I13, IDS_I14),
    IDS_N_MISSING = rowSums(is.na(across(all_of(single_ids)))) + is.na(IDS_APPETITE) + is.na(IDS_WEIGHT),
    ids = if_else(IDS_N_MISSING == 0,
                  rowSums(across(all_of(single_ids))) + IDS_APPETITE + IDS_WEIGHT,
                  NA_real_)
  ) %>% select(ROW_ID_ORIGINAL, ids)

# ---------- PSQI ----------
psqi_needed <- c("PSQI_I01","PSQI_I02","PSQI_I03","PSQI_I04","PSQI_I05A","PSQI_I05B","PSQI_I05C",
                 "PSQI_I05D","PSQI_I05E","PSQI_I05F","PSQI_I05G","PSQI_I05H","PSQI_I05I","PSQI_I05J",
                 "PSQI_I05J_NOTES","PSQI_I06","PSQI_I07","PSQI_I08","PSQI_I09")
if (length(setdiff(psqi_needed, names(raw))) > 0) stop("Missing PSQI variables: ", paste(setdiff(psqi_needed, names(raw)), collapse=", "))

psqi <- raw %>%
  transmute(
    ROW_ID_ORIGINAL,
    BEDTIME = parse_time_to_hours(PSQI_I01),
    LATENCY_MIN = to_num(PSQI_I02),
    WAKETIME = parse_time_to_hours(PSQI_I03),
    SLEEP_HOURS = to_num(PSQI_I04),
    I05A = ordinal_0_3_from_1_4(PSQI_I05A), I05B = ordinal_0_3_from_1_4(PSQI_I05B),
    I05C = ordinal_0_3_from_1_4(PSQI_I05C), I05D = ordinal_0_3_from_1_4(PSQI_I05D),
    I05E = ordinal_0_3_from_1_4(PSQI_I05E), I05F = ordinal_0_3_from_1_4(PSQI_I05F),
    I05G = ordinal_0_3_from_1_4(PSQI_I05G), I05H = ordinal_0_3_from_1_4(PSQI_I05H),
    I05I = ordinal_0_3_from_1_4(PSQI_I05I), I05J_STRICT = ordinal_0_3_from_1_4(PSQI_I05J),
    I05J_NOTE = !is.na(PSQI_I05J_NOTES) & trimws(as.character(PSQI_I05J_NOTES)) != "",
    QUALITY = ordinal_0_3_from_1_4(PSQI_I06), MEDS = ordinal_0_3_from_1_4(PSQI_I07),
    DAY_AWAKE = ordinal_0_3_from_1_4(PSQI_I08), ENTHUSIASM = ordinal_0_3_from_1_4(PSQI_I09)
  ) %>%
  mutate(
    HOURS_IN_BED = hours_in_bed(BEDTIME, WAKETIME),
    SLEEP_EFF_RAW = (SLEEP_HOURS / HOURS_IN_BED) * 100,
    sleep_eff_gt100 = !is.na(SLEEP_EFF_RAW) & SLEEP_EFF_RAW > 100,
    SLEEP_EFF_CAPPED = if_else(!is.na(SLEEP_EFF_RAW), pmin(SLEEP_EFF_RAW, 100), NA_real_),
    C1 = QUALITY,
    C2 = score_latency_component(score_latency_minutes(LATENCY_MIN) + I05A),
    C3 = score_sleep_duration(SLEEP_HOURS),
    C4 = score_efficiency(SLEEP_EFF_CAPPED),
    I05J_MAIN = case_when(
      !is.na(I05J_STRICT) ~ I05J_STRICT,
      is.na(I05J_STRICT) & !I05J_NOTE ~ 0,
      TRUE ~ NA_real_),
    C5_STRICT = score_disturbance(I05B+I05C+I05D+I05E+I05F+I05G+I05H+I05I+I05J_STRICT),
    C5_MAIN   = score_disturbance(I05B+I05C+I05D+I05E+I05F+I05G+I05H+I05I+I05J_MAIN),
    C6 = MEDS,
    C7 = score_daytime(DAY_AWAKE + ENTHUSIASM),
    MISS_MAIN = rowSums(is.na(across(c(C1,C2,C3,C4,C5_MAIN,C6,C7)))),
    MISS_STRICT = rowSums(is.na(across(c(C1,C2,C3,C4,C5_STRICT,C6,C7)))),
    psqi_f = if_else(MISS_MAIN == 0, C1+C2+C3+C4+C5_MAIN+C6+C7, NA_real_),
    psqi_strict_f = if_else(MISS_STRICT == 0, C1+C2+C3+C4+C5_STRICT+C6+C7, NA_real_)
  ) %>%
  select(ROW_ID_ORIGINAL, psqi_f, psqi_strict_f, sleep_eff_gt100, SLEEP_EFF_RAW)

# ---------- primary raw-derived variables ----------
base <- raw %>%
  transmute(
    ROW_ID_ORIGINAL, SIC, SGROUP,
    cesd = valid_range(CES_D_SCORE_SUM_CES_D, 0, 60),
    age_f = valid_range(ADULT_PROB_AGE, 0, 120),
    sex_raw = to_num(ADULT_PROB_GENDER),
    female_f = case_when(sex_raw == 1 ~ 0, sex_raw == 2 ~ 1, TRUE ~ NA_real_),
    bmi_f = valid_range(BMI_BMI, 10, 80),
    smoking_raw = to_num(TOB2_SMOKING_STATUS_CURATED),
    current_smoking_f = case_when(smoking_raw == 2 ~ 1, smoking_raw %in% c(0,1) ~ 0, TRUE ~ NA_real_),
    diabetes_num = case_when(to_num(ADA_DS) == 0 ~ 0, to_num(ADA_DS) == 1 ~ 1, TRUE ~ NA_real_),
    life_es = to_num(ES_ERNAEHRUNGSSCORE),
    il6_raw_num = to_num(IL6_S_NUM_VALUE), il6_flag = to_num(IL6_S_VALUE_FLAG),
    hscrp_raw_num = to_num(CRPHS_S_NUM_VALUE), hscrp_flag = to_num(CRPHS_S_VALUE_FLAG)
  ) %>%
  mutate(
    il6_final = lab_primary(il6_raw_num, il6_flag, "IL-6"),
    hscrp_final = lab_primary(hscrp_raw_num, hscrp_flag, "hsCRP"),
    il6_threshold_sens = lab_boundary_sensitivity(il6_raw_num, il6_flag),
    log_il6 = log(il6_final), log_hscrp = log(hscrp_final),
    log_il6_alt = log(il6_threshold_sens)
  )

# ---------- study-specific FFQ score ----------
ffq_map <- c(
  pro_ready="FFQ_F0026", pro_white="FFQ_F0037", pro_cake="FFQ_F0041", pro_sweets="FFQ_F0042", pro_meat="FFQ_F0024",
  anti_fish="FFQ_F0025", anti_rawveg="FFQ_F0029", anti_fruit="FFQ_F0030", anti_wholegrain="FFQ_F0035", anti_veg="FFQ_F0027")
if (length(setdiff(unname(ffq_map), names(raw))) > 0) stop("Missing FFQ items: ", paste(setdiff(unname(ffq_map), names(raw)), collapse=", "))

diet <- raw %>%
  transmute(
    ROW_ID_ORIGINAL,
    pro_ready=ffq_invert(FFQ_F0026), pro_white=ffq_invert(FFQ_F0037), pro_cake=ffq_invert(FFQ_F0041),
    pro_sweets=ffq_invert(FFQ_F0042), pro_meat=ffq_invert(FFQ_F0024),
    anti_fish=ffq_invert(FFQ_F0025), anti_rawveg=ffq_invert(FFQ_F0029), anti_fruit=ffq_invert(FFQ_F0030),
    anti_wholegrain=ffq_invert(FFQ_F0035), anti_veg=ffq_invert(FFQ_F0027)
  ) %>%
  mutate(
    diet_n_missing = rowSums(is.na(across(-ROW_ID_ORIGINAL))),
    diet_pro = pro_ready+pro_white+pro_cake+pro_sweets+pro_meat,
    diet_anti = anti_fish+anti_rawveg+anti_fruit+anti_wholegrain+anti_veg,
    diet = if_else(diet_n_missing == 0, diet_anti - diet_pro, NA_real_)
  ) %>% select(ROW_ID_ORIGINAL, diet, diet_anti, diet_pro, diet_n_missing)

# ---------- corrected alcohol ----------
alc <- read.csv2(alcohol_file, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8-BOM")
if (!all(c("SIC","GRUPPE","P_ALK_drinks_5") %in% names(alc))) stop("Required alcohol columns not found")
alc_small <- alc %>%
  transmute(SIC=as.character(SIC), SGROUP=as.character(GRUPPE), alcohol_f=to_num(P_ALK_drinks_5)) %>%
  group_by(SIC, SGROUP) %>%
  summarise(alcohol_f = if (sum(!is.na(alcohol_f)) > 0) first(alcohol_f[!is.na(alcohol_f)]) else NA_real_, .groups="drop")
if (any(duplicated(alc_small[c("SIC","SGROUP")]))) stop("Alcohol join is not unique by SIC+SGROUP")

# ---------- current actometry table ----------
act <- read.csv(actometry_file, stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8-BOM")
act$SIC <- as.character(act$PSIC); act$SGROUP <- as.character(act$GRUPPE)
days <- c("Mo","Di","Mi","Do","Fr","Sa","So")
flag_cols <- paste0("V_", days, "_PP")
step_cols <- paste0("V_", days, "_PP_ST")
needed_act <- c("SIC","SGROUP",flag_cols,step_cols,"P_TSA_PP_ST_mean_all")
if (length(setdiff(needed_act, names(act))) > 0) stop("Missing actometry columns: ", paste(setdiff(needed_act,names(act)),collapse=", "))

for (v in c(flag_cols, step_cols, "P_TSA_PP_ST_mean_all")) act[[v]] <- to_num(act[[v]])
act$steps_valid_days_final <- rowSums(as.data.frame(lapply(act[flag_cols], function(x) x == 1)), na.rm = TRUE)
# Independent QC mean using only evaluable days
step_eval <- as.data.frame(mapply(function(s, f) ifelse(f == 1, s, NA_real_), act[step_cols], act[flag_cols], SIMPLIFY = FALSE))
act$steps_mean_recomputed_qc <- rowMeans(step_eval, na.rm = TRUE)
act$steps_mean_recomputed_qc[act$steps_valid_days_final == 0] <- NA_real_
act$steps_mean_final <- ifelse(act$steps_valid_days_final >= 4, act$P_TSA_PP_ST_mean_all, NA_real_)
act$steps <- act$steps_mean_final / 1000
act$steps_1000_5d <- ifelse(act$steps_valid_days_final >= 5, act$P_TSA_PP_ST_mean_all / 1000, NA_real_)

act_small <- act %>%
  select(SIC, SGROUP, steps_valid_days_final, steps_mean_final, steps, steps_1000_5d, steps_mean_recomputed_qc, P_TSA_PP_ST_mean_all) %>%
  group_by(SIC, SGROUP) %>% slice(1) %>% ungroup()
if (any(duplicated(act_small[c("SIC","SGROUP")]))) stop("Actometry join is not unique by SIC+SGROUP")

# ---------- combine row-matched scores, visit-matched external derivatives ----------
full <- base %>%
  left_join(ids_dat, by="ROW_ID_ORIGINAL") %>%
  left_join(psqi, by="ROW_ID_ORIGINAL") %>%
  left_join(diet, by="ROW_ID_ORIGINAL") %>%
  left_join(alc_small, by=c("SIC","SGROUP")) %>%
  left_join(act_small, by=c("SIC","SGROUP"))

if (nrow(full) != nrow(raw)) stop("Join changed raw row count: ", nrow(full), " vs ", nrow(raw))

# ---------- deduplicate: one person, main > pilot > other ----------
final <- full %>%
  mutate(visit_priority = case_when(SGROUP == "A1_HAUPT01" ~ 1L, SGROUP == "A1_PILOT" ~ 2L, TRUE ~ 3L)) %>%
  group_by(SIC) %>%
  arrange(visit_priority, ROW_ID_ORIGINAL, .by_group=TRUE) %>%
  slice(1) %>% ungroup() %>%
  select(-visit_priority)

# ---------- QC ----------
qc <- tibble(
  check = c(
    "rows raw", "unique SIC raw", "rows final", "unique SIC final", "duplicated SIC final",
    "A1_HAUPT01 final", "A1_PILOT final",
    "valid IDS", "valid CES-D official", "valid PSQI main", "valid PSQI strict", "sleep efficiency >100%",
    "valid steps >=4 days", "valid steps >=5 days", "valid diet", "valid LIFE-ES",
    "valid IL-6 primary", "IL-6 flag 0 (<)", "IL-6 flag 1 (=)", "valid hsCRP primary", "hsCRP flag 0 (<)", "hsCRP flag 1 (=)",
    "valid BMI", "valid current smoking", "valid corrected alcohol", "valid diabetes"
  ),
  value = c(
    nrow(raw), n_distinct(raw$SIC), nrow(final), n_distinct(final$SIC), sum(duplicated(final$SIC)),
    sum(final$SGROUP == "A1_HAUPT01", na.rm=TRUE), sum(final$SGROUP == "A1_PILOT", na.rm=TRUE),
    sum(!is.na(final$ids)), sum(!is.na(final$cesd)), sum(!is.na(final$psqi_f)), sum(!is.na(final$psqi_strict_f)), sum(final$sleep_eff_gt100,na.rm=TRUE),
    sum(!is.na(final$steps)), sum(!is.na(final$steps_1000_5d)), sum(!is.na(final$diet)), sum(!is.na(final$life_es)),
    sum(!is.na(final$il6_final)), sum(final$il6_flag==0,na.rm=TRUE), sum(final$il6_flag==1,na.rm=TRUE),
    sum(!is.na(final$hscrp_final)), sum(final$hscrp_flag==0,na.rm=TRUE), sum(final$hscrp_flag==1,na.rm=TRUE),
    sum(!is.na(final$bmi_f)), sum(!is.na(final$current_smoking_f)), sum(!is.na(final$alcohol_f)), sum(!is.na(final$diabetes_num))
  )
)
print(qc, n=Inf)

# Additional actometry consistency check
act_diff <- abs(final$steps_mean_recomputed_qc - final$P_TSA_PP_ST_mean_all)
cat("\nMax |recomputed daily mean - project aggregate| among comparable rows:",
    max(act_diff, na.rm=TRUE), "\n")

# Key descriptive checks
cat("\nKey descriptives after final deduplication:\n")
cat(sprintf("IDS: n=%d, mean=%.4f, SD=%.4f\n", sum(!is.na(final$ids)), mean(final$ids,na.rm=TRUE), sd(final$ids,na.rm=TRUE)))
cat(sprintf("CES-D: n=%d, mean=%.4f, SD=%.4f\n", sum(!is.na(final$cesd)), mean(final$cesd,na.rm=TRUE), sd(final$cesd,na.rm=TRUE)))
cat(sprintf("PSQI main: n=%d, mean=%.4f, SD=%.4f\n", sum(!is.na(final$psqi_f)), mean(final$psqi_f,na.rm=TRUE), sd(final$psqi_f,na.rm=TRUE)))
cat(sprintf("Steps >=4d: n=%d, mean=%.2f, SD=%.2f steps/day\n", sum(!is.na(final$steps_mean_final)), mean(final$steps_mean_final,na.rm=TRUE), sd(final$steps_mean_final,na.rm=TRUE)))
cat(sprintf("Diet: n=%d, mean=%.4f, SD=%.4f\n", sum(!is.na(final$diet)), mean(final$diet,na.rm=TRUE), sd(final$diet,na.rm=TRUE)))
cat(sprintf("IL-6 primary: n=%d, median=%.4f, Q1=%.4f, Q3=%.4f\n", sum(!is.na(final$il6_final)), median(final$il6_final,na.rm=TRUE), quantile(final$il6_final,.25,na.rm=TRUE), quantile(final$il6_final,.75,na.rm=TRUE)))
cat(sprintf("hsCRP primary: n=%d, median=%.4f, Q1=%.4f, Q3=%.4f\n", sum(!is.na(final$hscrp_final)), median(final$hscrp_final,na.rm=TRUE), quantile(final$hscrp_final,.25,na.rm=TRUE), quantile(final$hscrp_final,.75,na.rm=TRUE)))
cat(sprintf("Alcohol: n=%d, median=%.4f, Q1=%.4f, Q3=%.4f g/day\n", sum(!is.na(final$alcohol_f)), median(final$alcohol_f,na.rm=TRUE), quantile(final$alcohol_f,.25,na.rm=TRUE), quantile(final$alcohol_f,.75,na.rm=TRUE)))

# ---------- export ----------
write.csv(final, out_csv, row.names=FALSE, fileEncoding="UTF-8")
write.xlsx(list(QC=qc, Analysis_Variables=final), out_xlsx, overwrite=TRUE)
cat("\nWritten:", out_csv, "and", out_xlsx, "\n")
