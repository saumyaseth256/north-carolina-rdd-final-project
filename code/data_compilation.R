library(tidyverse)
library(readr)
library(readxl)
library(dplyr)
library(stringr)
library(rdrobust)
library(rddensity)

### download and unzip data

data_url = "https://penno365-my.sharepoint.com/:u:/g/personal/saumyase_upenn_edu/IQDlL-7P9Ti7RYc8CxdiJODBARwAgXd_nBKDkKx1610j5Wg?e=OCgPDh"
if (!dir.exists("data")) {
  options(timeout = 1200)
  download_url = paste0(sub("[?].*$", "", data_url), "?download=1")
  zip_path = tempfile(fileext = ".zip")
  download.file(download_url,
                destfile = zip_path,
                mode = "wb",
                method = "libcurl")
  if (!identical(readBin(zip_path, "raw", 2), charToRaw("PK")))
    stop("The download is not a zip file")
  top = setdiff(unique(sub(
    "/.*", "", unzip(zip_path, list = TRUE)$Name
  )), "__MACOSX")
  unzip(zip_path, exdir = if (identical(top, "data"))
    "."
    else
      "data")
  unlink(c(zip_path, "__MACOSX"), recursive = TRUE)
}

### data cleaning

# NCDPI data
accountability_data = read_xlsx("data/School Report Cards/src_datasets_2425_1_of_2/rcd_acc_spg2.xlsx") |>
  filter(subgroup == "ALL") |>
  select(
    year,
    agency_code,
    asm_option,
    k2_feeder,
    spg_score,
    spg_score_masking,
    spg_grade,
    spg_grade_masking,
    ach_score,
    eg_score,
    eg_status
  ) |>
  mutate(
    year = as.numeric(year),
    spg_score = as.numeric(spg_score),
    ach_score = as.numeric(ach_score),
    eg_score = as.numeric(eg_score)
  )
low_performing = read_xlsx("data/School Report Cards/src_datasets_2425_1_of_2/rcd_acc_lowperf.xlsx") |>
  select(year, agency_code, lp_school, rlp_school) |>
  mutate(year = as.numeric(year))
eds = read_xlsx("data/School Report Cards/src_datasets_2425_1_of_2/rcd_acc_eds.xlsx") |>
  mutate(year = as.numeric(year),
         pct_eds = if_else(is.na(pct_eds_masking), as.numeric(pct_eds), NA)) |>
  select(year, agency_code, pct_eds)
adm = read_xlsx("data/School Report Cards/src_datasets_2425_1_of_2/rcd_adm.xlsx") |>
  filter(is.na(category_code)) |>
  mutate(year = as.numeric(year), adm = as.numeric(avg_student_num)) |>
  select(year, agency_code, adm)
location = read_xlsx("data/School Report Cards/src_datasets_2425_2_of_2/rcd_location.xlsx",
                     col_types = "text") |>
  filter(agency_level == "SCH") |>
  mutate(
    year = as.numeric(year),
    charter = designation_Type == "C",
    title_i = if_else(title_i == "Y", 1, 0, missing = 0),
    alt_or_special = str_detect(school_type, "Alternative|Exceptional|Vocational") |
      str_detect(name, regex(
        "virtual|online|e-?learning", ignore_case = TRUE
      ))
  ) |>
  select(
    year,
    agency_code,
    name,
    lea_code,
    category_code,
    school_type,
    alt_or_special,
    charter,
    title_i
  )
test_takers = read_tsv(
  "data/School Report Cards/src_datasets_2425_1_of_2/rcd_acc_pc.txt",
  col_select = c(year, agency_code, standard, subject, grade, subgroup, den),
  col_types = cols(.default = col_character())
) |>
  filter(standard == "NotProf",
         subject == "ALL",
         grade == "ALL",
         year == "2022") |>
  mutate(year = as.numeric(year), den = as.numeric(den)) |>
  pivot_wider(
    id_cols = c(year, agency_code),
    names_from = subgroup,
    values_from = den,
    names_prefix = "n_"
  ) |>
  mutate(
    pct_black = n_BL7 / n_ALL * 100,
    pct_hispanic = n_HI7 / n_ALL * 100,
    pct_white = n_WH7 / n_ALL * 100,
    pct_asian = n_AS7 / n_ALL * 100,
    pct_el = n_ELS / n_ALL * 100,
    pct_swd = n_SWD / n_ALL * 100,
    pct_aig = n_AIG / n_ALL * 100
  ) |>
  select(year, agency_code, starts_with("pct_"))
demographics = location |>
  left_join(adm, by = c("year", "agency_code")) |>
  left_join(eds, by = c("year", "agency_code")) |>
  left_join(test_takers, by = c("year", "agency_code"))

# SLFS data
nc_fy2022_data = read_tsv(
  "data/SLFS/FY22/slfs22_1a.txt",
  col_types = cols(
    NCESSCH = "c",
    LEAID = "c",
    ST_SCHID = "c",
    SY_STATUS = "c",
    .default = col_guess()
  )
) |>
  filter(STABBR == "NC") |> select(
    "SCHOOL_YEAR",
    "NCESSCH",
    "LEAID",
    "ST_SCHID",
    "LEA_NAME",
    "SCH_NAME",
    "SCH_TYPE",
    "SY_STATUS",
    "LOCALE",
    "CNTY",
    "NMCNTY",
    "GSLO",
    "GSHI",
    "LEVEL",
    "CHARTER_TEXT",
    "CCDNF",
    "MEMBER",
    "FTE",
    # spending (all funds, "S" versions)
    "Z33S",
    "E13S",
    "V11S",
    "E17S",
    "V13S",
    "E07S",
    "V15S",
    "E08S",
    "V17S",
    "E09S",
    "V21S",
    "V40S",
    "V23S",
    "V45S",
    "V37S",
    "V90S",
    "V29S",
    "E11S",
    "V60S",
    "V65S",
    "CE4S",
    "CE5S",
    "TCURELSCS",
    "Z39S",
    "Z40S",
    "V03S",
    "V04S",
    "V93S",
    "V02S",
    "K14S",
    "K15S",
    # flags
    "FL_Z33S",
    "FL_E13S",
    "FL_V11S",
    "FL_E17S",
    "FL_V13S",
    "FL_E07S",
    "FL_V15S",
    "FL_E08S",
    "FL_V17S",
    "FL_E09S",
    "FL_V21S",
    "FL_V40S",
    "FL_V23S",
    "FL_V45S",
    "FL_V37S",
    "FL_V90S",
    "FL_V29S",
    "FL_E11S",
    "FL_V60S",
    "FL_V65S",
    "FL_CE4S",
    "FL_CE5S",
    "FL_Z39S",
    "FL_Z40S",
    "FL_V03S",
    "FL_V04S",
    "FL_V93S",
    "FL_V02S",
    "FL_K14S",
    "FL_K15S"
  ) |>
  # drop district records and schools closed at the start of the year
  filter(str_sub(NCESSCH, 8, 8) != "D", SY_STATUS != "2") |>
  # -1 missing, -2 not applicable, -3 / -9 suppressed --> NA
  mutate(across(MEMBER:K15S, ~ if_else(.x %in% c(-1, -2, -3, -9), NA, .x))) |>
  # formatting school id
  mutate(agency_code = ST_SCHID |> str_remove("^NC-") |> str_remove_all("-"))
nc_fy2023_data = read_tsv(
  "data/SLFS/FY23/slfs23_1a.txt",
  col_types = cols(
    NCESSCH = "c",
    LEAID = "c",
    ST_SCHID = "c",
    SY_STATUS = "c",
    .default = col_guess()
  )
) |>
  filter(STABBR == "NC") |> select(
    "SCHOOL_YEAR",
    "NCESSCH",
    "LEAID",
    "ST_SCHID",
    "LEA_NAME",
    "SCH_NAME",
    "SCH_TYPE",
    "SY_STATUS",
    "LOCALE",
    "CNTY",
    "NMCNTY",
    "GSLO",
    "GSHI",
    "LEVEL",
    "CHARTER_TEXT",
    "CCDNF",
    "MEMBER",
    "FTE",
    # spending (all funds, "S" versions)
    "Z33S",
    "E13S",
    "V11S",
    "E17S",
    "V13S",
    "E07S",
    "V15S",
    "E08S",
    "V17S",
    "E09S",
    "V21S",
    "V40S",
    "V23S",
    "V45S",
    "V37S",
    "V90S",
    "V29S",
    "E11S",
    "V60S",
    "V65S",
    "CE4S",
    "CE5S",
    "TCURELSCS",
    "Z39S",
    "Z40S",
    "V03S",
    "V04S",
    "V93S",
    "V02S",
    "K14S",
    "K15S",
    # flags
    "FL_Z33S",
    "FL_E13S",
    "FL_V11S",
    "FL_E17S",
    "FL_V13S",
    "FL_E07S",
    "FL_V15S",
    "FL_E08S",
    "FL_V17S",
    "FL_E09S",
    "FL_V21S",
    "FL_V40S",
    "FL_V23S",
    "FL_V45S",
    "FL_V37S",
    "FL_V90S",
    "FL_V29S",
    "FL_E11S",
    "FL_V60S",
    "FL_V65S",
    "FL_CE4S",
    "FL_CE5S",
    "FL_Z39S",
    "FL_Z40S",
    "FL_V03S",
    "FL_V04S",
    "FL_V93S",
    "FL_V02S",
    "FL_K14S",
    "FL_K15S"
  ) |>
  filter(str_sub(NCESSCH, 8, 8) != "D", SY_STATUS != "2") |>
  mutate(across(MEMBER:K15S, ~ if_else(.x %in% c(-1, -2, -3, -9), NA, .x))) |>
  mutate(ST_SCHID = case_when(ST_SCHID == "420" ~ "NC-650-420", .default = ST_SCHID)) |>
  mutate(agency_code = ST_SCHID |> str_remove("^NC-") |> str_remove_all("-"))
# per pupil spending
nc_fy2022_data = nc_fy2022_data |> filter(!is.na(MEMBER), MEMBER > 0) |> mutate(
  ppe_total = TCURELSCS / MEMBER,
  ppe_instruction = E13S / MEMBER,
  ppe_student_supp = E17S / MEMBER,
  ppe_instr_staff = E07S /
    MEMBER,
  ppe_school_admin = E09S / MEMBER,
  ppe_general_admin = E08S / MEMBER,
  ppe_om = V40S /
    MEMBER,
  ppe_transport = V45S / MEMBER,
  ppe_business = V90S / MEMBER,
  ppe_food = E11S / MEMBER,
  ppe_districtwide = CE4S /
    MEMBER,
  teacher_sal_pp = Z39S / MEMBER,
  student_teacher = if_else(FTE > 0, MEMBER / FTE, NA)
)
nc_fy2023_data = nc_fy2023_data |> filter(!is.na(MEMBER), MEMBER > 0) |> mutate(
  ppe_total = TCURELSCS / MEMBER,
  ppe_instruction = E13S / MEMBER,
  ppe_student_supp = E17S / MEMBER,
  ppe_instr_staff = E07S /
    MEMBER,
  ppe_school_admin = E09S / MEMBER,
  ppe_general_admin = E08S / MEMBER,
  ppe_om = V40S /
    MEMBER,
  ppe_transport = V45S / MEMBER,
  ppe_business = V90S / MEMBER,
  ppe_food = E11S / MEMBER,
  ppe_districtwide = CE4S /
    MEMBER,
  teacher_sal_pp = Z39S / MEMBER,
  student_teacher = if_else(FTE > 0, MEMBER / FTE, NA)
)

### setting up for the RDD

# step 1: separating achievement from growth for 2022 accountability data and creating running variables for each
#   1 = C+  & exceeded       2 = C+  & not exceeded
#   3 = D/F & exceeded       4 = D/F & not exceeded  (= low performing)
rating_data = accountability_data |> filter(year == 2022) |>
  left_join(low_performing, by = c("year", "agency_code")) |>
  left_join(demographics, by = c("year", "agency_code")) |>
  mutate(
    run_spg = spg_score - 55,
    run_eg = eg_score - 85,
    above_c = if_else(spg_score >= 55, 1, 0),
    exceeded = if_else(eg_score >= 85, 1, 0),
    cell = case_when(
      above_c == 1 & exceeded == 1 ~ 1,
      above_c == 1 & exceeded == 0 ~ 2,
      above_c == 0 &
        exceeded == 1 ~ 3,
      above_c == 0 & exceeded == 0 ~ 4
    )
  )
# filtering to the required sample
rating_data = rating_data |> filter(
  asm_option == "N",
  k2_feeder == "N",
  is.na(spg_score_masking),
  is.na(spg_grade_masking),!is.na(spg_score),
  !is.na(eg_score),
  !(charter %in% TRUE),
  !(alt_or_special %in% TRUE)
)

# step 2: merge accountability data (for 2022) with SLFS data (for 2022 and 2023)
# and define the outcome variable to be the difference in per-pupil spending (of various categories)
# between FY22 and FY23. FY23 is the spending after the grades came out, while FY22 is the spending
# before anyone saw the accountability ratings (serves as a placebo)
# note: ppe = per-pupil expenditure
ppe_vars = c(
  "ppe_total",
  "ppe_instruction",
  "ppe_student_supp",
  "ppe_instr_staff",
  "ppe_school_admin",
  "ppe_general_admin",
  "ppe_om",
  "ppe_transport",
  "ppe_business",
  "ppe_food",
  "ppe_districtwide",
  "teacher_sal_pp",
  "student_teacher"
)
slfs_rd = rating_data |>
  # t1 = FY2023
  inner_join(
    nc_fy2023_data |> select(agency_code, NCESSCH, LEAID, all_of(ppe_vars)) |>
      rename_with( ~ paste0(., "_t1"), all_of(ppe_vars)),
    by = "agency_code"
  ) |>
  # t0 = FY2022
  inner_join(nc_fy2022_data |> select(agency_code, all_of(ppe_vars)) |>
               rename_with( ~ paste0(., "_t0"), all_of(ppe_vars)),
             by = "agency_code")
# change in each ppe spending category
for (v in ppe_vars) {
  slfs_rd[[paste0(v, "_change")]] = slfs_rd[[paste0(v, "_t1")]] - slfs_rd[[paste0(v, "_t0")]]
}

# step 3a: adding covariates
slfs_rd = slfs_rd |> filter(!is.na(pct_eds), !is.na(adm), !is.na(ppe_total_change)) |>
  mutate(
    miss_black = if_else(is.na(pct_black), 1, 0),
    pct_black_f = replace_na(pct_black, 0),
    miss_hispanic = if_else(is.na(pct_hispanic), 1, 0),
    pct_hispanic_f = replace_na(pct_hispanic, 0),
    miss_el = if_else(is.na(pct_el), 1, 0),
    pct_el_f = replace_na(pct_el, 0),
    miss_swd = if_else(is.na(pct_swd), 1, 0),
    pct_swd_f = replace_na(pct_swd, 0)
  )
# step 3b: descriptive statistics, overall and by cell of the 2x2
desc_vars = c(
  "SPG score" = "spg_score",
  "Growth score" = "eg_score",
  "Low-performing (%)" = "lp",
  "Enrollment (ADM)" = "adm",
  "Econ. disadvantaged (%)" = "pct_eds",
  "Black (%)" = "pct_black",
  "Hispanic (%)" = "pct_hispanic",
  "English learners (%)" = "pct_el",
  "Students w/ disabilities (%)" = "pct_swd",
  "Title I (%)" = "title_i",
  "Total PPE, FY22" = "ppe_total_t0",
  "Total PPE, FY23" = "ppe_total_t1",
  "Change in total PPE" = "ppe_total_change",
  "Instruction PPE, FY22" = "ppe_instruction_t0",
  "Student support PPE, FY22" = "ppe_student_supp_t0",
  "Instr. staff support PPE, FY22" = "ppe_instr_staff_t0",
  "School admin. PPE, FY22" = "ppe_school_admin_t0",
  "Students per teacher, FY22" = "student_teacher_t0"
)
desc_data = slfs_rd |> mutate(lp = if_else(lp_school == "Y", 1, 0) * 100,
                              title_i = title_i * 100)
desc_table = bind_rows(desc_data |> mutate(group = "All"),
                       desc_data |> mutate(group = paste("Cell", cell))) |>
  group_by(group) |>
  summarise(across(all_of(desc_vars), ~ mean(.x, na.rm = TRUE)), "N (schools)" = n()) |>
  pivot_longer(-group, names_to = "variable") |>
  pivot_wider(names_from = group, values_from = value) |>
  mutate(variable = factor(variable, levels = c(names(desc_vars), "N (schools)"))) |>
  arrange(variable)
print(desc_table, n = Inf)

# step 4: setting up 4 RDDs within the 2x2 setup. Note that only 2v4 and 3v4 put low-performance at stake
# thus, if 2v4 and 3v4 show effects but 1v2 and 1v3 do not --> districts respond to the low-performance label, not the grade/growth label
rd_12 = slfs_rd |> filter(above_c == 1) |> mutate(running = run_eg, above = exceeded)
rd_13 = slfs_rd |> filter(exceeded == 1) |> mutate(running = run_spg, above = above_c)
rd_24 = slfs_rd |> filter(exceeded == 0) |> mutate(running = run_spg, above = above_c)
rd_34 = slfs_rd |> filter(above_c == 0) |> mutate(running = run_eg, above = exceeded)
# looking at how many schools are on each side, and near the cutoff
rd_12 |> count(above)
rd_13 |> count(above)
rd_24 |> count(above)
rd_34 |> count(above)
rd_13 |> filter(abs(running) <= 5) |> count(running)
rd_24 |> filter(abs(running) <= 5) |> count(running)
rd_12 |> filter(abs(running) <= 5) |> count(bin = floor(running))
rd_34 |> filter(abs(running) <= 5) |> count(bin = floor(running))
# the final sample includes 2,248 schools
length(unique(slfs_rd$agency_code))

# step 5: setting up a function to estimate the RDDs and checking assumptions
rd_est = function(data,
                  outcome,
                  covs = NULL,
                  h = NULL,
                  c = 0,
                  label = "",
                  kernel = "uniform") {
  tryCatch({
    fit = suppressWarnings(
      rdrobust(
        y = data[[outcome]],
        x = data$running,
        c = c,
        kernel = kernel,
        cluster = data$LEAID,
        masspoints = "adjust",
        covs = covs,
        h = h
      )
    )
    tibble(
      spec = label,
      outcome = outcome,
      estimate = fit$coef[1],
      p_robust = fit$pv[3],
      ci_low = fit$ci[3, 1],
      ci_high = fit$ci[3, 2],
      bandwidth = fit$bws[1, 1],
      n_left = fit$N_h[1],
      n_right = fit$N_h[2],
      error = NA_character_
    )
  }, error = function(e) {
    tibble(
      spec = label,
      outcome = outcome,
      estimate = NA_real_,
      p_robust = NA_real_,
      ci_low = NA_real_,
      ci_high = NA_real_,
      bandwidth = NA_real_,
      n_left = NA_real_,
      n_right = NA_real_,
      error = conditionMessage(e)
    )
  })
}
# making covariates into a matrix
demo_covs = function(data) {
  cbind(
    data$pct_eds,
    data$pct_black_f,
    data$miss_black,
    data$pct_hispanic_f,
    data$miss_hispanic,
    data$pct_el_f,
    data$miss_el,
    data$pct_swd_f,
    data$miss_swd,
    data$adm
  )
}
# checking assumptions and specifying the models
run_comparison = function(data, name) {
  # checking assumption 1: no manipulation of the running variable using rddensity
  dens_p = tryCatch(
    suppressWarnings(rddensity(X = data$running))$test$p_jk,
    error = function(e)
      NA_real_
  )
  density_test = tibble(comparison = name, density_p = dens_p)
  # checking assumption 2: balance of covariates on either side of the threshold by running each pre-characteristic as the outcome
  balance = bind_rows(
    rd_est(data, "pct_eds", label = "balance"),
    rd_est(data, "pct_black", label = "balance"),
    rd_est(data, "pct_hispanic", label = "balance"),
    rd_est(data, "pct_el", label = "balance"),
    rd_est(data, "pct_swd", label = "balance"),
    rd_est(data, "adm", label = "balance"),
    rd_est(data, "ppe_total_t0", label = "placebo: FY22 level")
  ) |>
    mutate(comparison = name)
  # model specifications (outcome = change in total per pupil spending)
  # S1: no controls (main estimate)
  # S2: + demographics (check if main estimate is sensitive to controls)
  # S3: + demographics + FY22 spending level (allows schools with unusual FY22 spending to revert toward the mean; check if main estimate is sensitive to controls)
  # robustness check of S1
  # S4: fixed bandwidths 4, 7, 10
  specs = bind_rows(
    rd_est(data, "ppe_total_change", label = "S1 main"),
    rd_est(
      data,
      "ppe_total_change",
      covs = demo_covs(data),
      label = "S2 + demographics"
    ),
    rd_est(
      data,
      "ppe_total_change",
      covs = cbind(demo_covs(data), data$ppe_total_t0),
      label = "S3 + demographics + FY22 level"
    ),
    rd_est(data, "ppe_total_change", h = 4, label = "S4 h = 4"),
    rd_est(data, "ppe_total_change", h = 7, label = "S4 h = 7"),
    rd_est(data, "ppe_total_change", h = 10, label = "S4 h = 10")
  ) |>
    mutate(comparison = name)
  # estimating the main specification S1 for each spending category
  categories = bind_rows(
    rd_est(data, "ppe_instruction_change", label = "category"),
    rd_est(data, "ppe_student_supp_change", label = "category"),
    rd_est(data, "ppe_instr_staff_change", label = "category"),
    rd_est(data, "ppe_school_admin_change", label = "category"),
    rd_est(data, "ppe_om_change", label = "category"),
    rd_est(data, "teacher_sal_pp_change", label = "category"),
    rd_est(data, "student_teacher_change", label = "category")
  ) |>
    mutate(comparison = name)
  list(
    density = density_test,
    balance = balance,
    specs = specs,
    categories = categories
  )
}

# step 6: running all 4 RDDs
res_12 = try(run_comparison(rd_12, "1 vs 2"))
res_13 = try(run_comparison(rd_13, "1 vs 3"))
res_24 = try(run_comparison(rd_24, "2 vs 4"))
res_34 = try(run_comparison(rd_34, "3 vs 4"))
all_res = list(res_12, res_13, res_24, res_34)
all_res = all_res[!sapply(all_res, inherits, "try-error")]

# step 7: result tables
# checking density at either side of the cut-offs (assumption 1)
density_table = bind_rows(lapply(all_res, `[[`, "density"))
density_table
# checking balance at either side of the cut-offs (assumption 2)
balance_table = bind_rows(lapply(all_res, `[[`, "balance")) |>
  select(comparison,
         outcome,
         estimate,
         p_robust,
         ci_low,
         ci_high,
         n_left,
         n_right)
print(balance_table, n = Inf)
# estimating results
spec_table = bind_rows(lapply(all_res, `[[`, "specs")) |>
  select(comparison,
         spec,
         estimate,
         p_robust,
         ci_low,
         ci_high,
         bandwidth,
         n_left,
         n_right)
print(spec_table, n = Inf)
# estimating results by categories
category_table = bind_rows(lapply(all_res, `[[`, "categories")) |>
  select(comparison,
         outcome,
         estimate,
         p_robust,
         ci_low,
         ci_high,
         n_left,
         n_right)
print(category_table, n = Inf)
# save outputs
dir.create("output", showWarnings = FALSE)
write_csv(density_table, "output/rd_density_2022.csv")
write_csv(balance_table, "output/rd_balance_2022.csv")
write_csv(spec_table, "output/rd_specs_2022.csv")
write_csv(category_table, "output/rd_categories_2022.csv")
write_csv(desc_table, "output/descriptives_2022.csv")

# step 8: RD plots
dir.create("plots", showWarnings = FALSE)
# 2 vs 4
plot_24 = rdplot(
  y = rd_24$ppe_total_change,
  x = rd_24$running,
  c = 0,
  p = 1,
  kernel = "uniform",
  h = 10,
  subset = abs(rd_24$running) <= 10,
  x.label = "2022 performance score, relative to the C cutoff (55)",
  y.label = "Change in per-pupil spending, FY22 to FY23 ($)",
  title = "Change in per-pupil spending at the C/D cutoff, for schools that did not exceed growth in 2022\n(left of 0: D and labeled low-performing; right of 0: C)"
)
ggsave(
  "plots/rd_2v4_cd_cutoff_not_exceeded.png",
  plot_24$rdplot,
  width = 9,
  height = 6,
  dpi = 300
)
# 1 vs 3
plot_13 = rdplot(
  y = rd_13$ppe_total_change,
  x = rd_13$running,
  c = 0,
  p = 1,
  kernel = "uniform",
  h = 10,
  subset = abs(rd_13$running) <= 10,
  x.label = "2022 performance score, relative to the C cutoff (55)",
  y.label = "Change in per-pupil spending, FY22 to FY23 ($)",
  title = "Change in per-pupil spending at the C/D cutoff, for schools that exceeded growth in 2022\n(left of 0: D; right of 0: C; neither side labeled low-performing)"
)
ggsave(
  "plots/rd_1v3_cd_cutoff_exceeded.png",
  plot_13$rdplot,
  width = 9,
  height = 6,
  dpi = 300
)
# 1 vs 2
plot_12 = rdplot(
  y = rd_12$ppe_total_change,
  x = rd_12$running,
  c = 0,
  p = 1,
  kernel = "uniform",
  h = 10,
  subset = abs(rd_12$running) <= 10,
  x.label = "2022 growth score, relative to the 'exceeded' cutoff (85)",
  y.label = "Change in per-pupil spending, FY22 to FY23 ($)",
  title = "Change in per-pupil spending at the growth cutoff, for schools rated C or above in 2022\n(left of 0: met or did not meet growth; right of 0: exceeded growth)"
)
ggsave(
  "plots/rd_1v2_growth_cutoff_c_or_above.png",
  plot_12$rdplot,
  width = 9,
  height = 6,
  dpi = 300
)
# 3 vs 4
plot_34 = rdplot(
  y = rd_34$ppe_total_change,
  x = rd_34$running,
  c = 0,
  p = 1,
  kernel = "uniform",
  h = 10,
  subset = abs(rd_34$running) <= 10,
  x.label = "2022 growth score, relative to the 'exceeded' cutoff (85)",
  y.label = "Change in per-pupil spending, FY22 to FY23 ($)",
  title = "Change in per-pupil spending at the growth cutoff, for schools rated D or F in 2022\n(left of 0: labeled low-performing; right of 0: exceeded growth, not low-performing)"
)
ggsave(
  "plots/rd_3v4_growth_cutoff_d_or_f.png",
  plot_34$rdplot,
  width = 9,
  height = 6,
  dpi = 300
)
