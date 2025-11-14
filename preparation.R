################################################################# PACKAGES

install.packages(setdiff("pacman", rownames(installed.packages())))
library(pacman)
pacman::p_load(
  dplyr, # data wrangling, merging etc.
  ggplot2, # plots
  haven, # .dta imports
  magrittr, # pipes
  margins, # average marginal effects
  modelsummary, # balance table
  patchwork, # plot grid
  pscl, # pseudo-R2
  scales, # plot grid
  tibble # better data frames
)

############################################################# PACKAGES END




#################################################################### PATHS

# set paths
suf <- file.path("<path>", "<to>", "<suf>")
restricted <- file.path("<path>", "<to>", "<restricted>")

contact_path <- file.path("<path>", "<to>", "<folder>", "<where>", "<contact.dta>", "<lives>")

################################################################ PATHS END




################################################################### IMPORT

hbrutto <- haven::read_dta(file.path(suf, "hbrutto.dta")) %>% dplyr::filter(sample1 %in% c(30, 31, 34, 41))
bl_ref_hbrutto <- hbrutto %>% dplyr::filter(syear == 2021)
bm_ref_hbrutto <- hbrutto %>% dplyr::filter(syear == 2022)
bn_ref_hbrutto <- hbrutto %>% dplyr::filter(syear == 2023)

bm_ref_pbrutto <- haven::read_dta(file.path(suf, "pbrutto.dta")) %>% dplyr::filter(sample1 %in% c(30, 31, 34, 41) & syear == 2022)

ref_pgen <- haven::read_dta(file.path(suf, "pgen.dta")) %>% dplyr::filter(syear <= 2022)
bm_ref_hl <- haven::read_dta(file.path(suf, "hl.dta")) %>% dplyr::filter(syear == 2022)

bm_ref_ppathl <- haven::read_dta(file.path(suf, "ppathl.dta"))

if (FALSE) bm_ref_contact <- haven::read_dta(file.path(contact_path, "contact.dta"))

############################################################### IMPORT END




#################################################################### MERGE

bm_ref_haapor <- bm_ref_hbrutto %>%
  dplyr::left_join( # add haapor code from previous wave
    bl_ref_hbrutto %>%
      dplyr::select(hid, haapor) %>%
      dplyr::rename(haapor_lag = haapor),
    by = "hid"
  ) %>%
  dplyr::mutate( # define DV: 1 = either at least matrix, hh, or one pe completed, else 0
    participation = case_when(
      haapor < 2000 | haapor %in% c(2353, 2354) ~ 1,
      haapor == 2111 ~ 2,
      haapor == 2351 ~ 3,
      TRUE ~ 4
    ),
    participation = haven::labelled(participation,
      labels = c(
        "Participation (1.*, 2.353, 2.354)" = 1,
        "Panel drop-out (2.111)" = 2,
        "Temporary refusal (2.351)" = 3,
        "Other non-participation" = 4
      )
    ),
    participation = haven::as_factor(participation),
    participation_lag = case_when(
      haapor_lag < 2000 | haapor_lag %in% c(2353, 2354) ~ 1,
      !is.na(haapor_lag) ~ 2,
      TRUE ~ 3
    ),
    participation_lag = haven::labelled(participation_lag,
      labels = c(
        "Completed in previous survey wave" = 1,
        "Temporary refusal in previous wave" = 2,
        "Split-household" = 3
      )
    )
  )

# ineligibles need to be excluded from data used in regression analysis.
# they are, however, part of table 1 ("Other non-participation"), which
# is why `experiment_data` is a subset of `bm_ref_haapor`.

experiment_data <- bm_ref_haapor %>%
  dplyr::rename(intk = intk_v2, bula = bula_v2) %>%
  dplyr::filter(!(haapor %in% c(2310, 2322, 4200, 4400, 4500) | intk < 1)) # remove ineligibles and uncontacted

# see how exclusion of ineligibles affects sample size across treatment and control
table(bm_ref_haapor$incentive2, useNA = "ifany")
table(experiment_data$incentive2, useNA = "ifany")

# generate dependent variable and lag variables for regression analysis
experiment_data %<>%
  dplyr::mutate(
    participation_d = ifelse(haapor < 2000 | haapor %in% c(2353, 2354), 1, 0), # dichotimised outcome
    participation_lag_d = ifelse(participation_lag == 1, 1, 0), # completed in previous wave
    tmp_lag_d = ifelse(participation_lag == 2, 1, 0), # temporary drop-out in previous wave
  )

# iv: number of interviewer contacts, household size
experiment_data %<>%
  dplyr::mutate(
    treatment = ifelse(incentive2 == 11, 1, 0), # incentive2 is either equal 11 (pre&post) or 8 (post)
    intk = case_when( # number of interviewer contacts with household
      intk < 3 ~ 1, # 1-2 contacts
      intk < 6 ~ 2, # 3-5 contacts
      TRUE ~ 3 # 6+ contacts
    ),
    hhgr = case_when( # household size
      hhgr == 1 ~ 1, # single-hh
      hhgr < 4 ~ 2, # 2-3 person-hh
      hhgr < 6 ~ 3, # 4-5 person-hh
      TRUE ~ 4 # 6+ person-hh
    )
  )

# iv: number of waves household participated (either at least hh-matrix, hh, or one pe) between 2015-2021
experiment_data <- hbrutto %>%
  dplyr::filter(hergs_v2 < 20 & syear < 2022) %>%
  dplyr::group_by(hid) %>%
  dplyr::summarise(number_waves = n(), .groups = "drop") %>%
  dplyr::right_join(experiment_data, by = "hid") %>%
  dplyr::mutate(
    number_waves = ifelse(is.na(number_waves), 0, number_waves),
    number_waves = case_when(
      number_waves < 2 ~ 1, # < 2
      number_waves < 4 ~ 2, # 2-3
      number_waves < 6 ~ 3, # 4-5
      number_waves > 5 ~ 4 # 6+
    )
  )

# iv: anchor person age, anchor person sex
experiment_data <- bm_ref_pbrutto %>%
  dplyr::filter(stell_v2 == 0) %>%
  dplyr::select(pid, hid, geburt_v2, sex_v2, pnat_v3, zupan_v3) %>%
  dplyr::right_join(experiment_data, by = "hid") %>%
  dplyr::mutate(
    age = ifelse(!is.na(geburt_v2) & geburt_v2 > 0, 2022 - geburt_v2, NA_integer_),
    age_cat = case_when(
      is.na(age) ~ NA_integer_,
      age < 31 ~ 1, # 17-30
      age < 41 ~ 2, # 31-40
      age < 56 ~ 3, # 41-55
      age > 55 ~ 4 # 56+
    ),
    female = case_when(
      is.na(sex_v2) ~ NA_integer_,
      sex_v2 == 2 ~ 1,
      sex_v2 == 1 ~ 0
    )
  )

################################################################ MERGE END
