############################################################ TABLE 1: 2022

experiment_data %>%
  dplyr::group_by(participation, incentive2) %>%
  dplyr::summarise(abs = n(), .groups = "drop") %>%
  dplyr::ungroup() %>%
  tidyr::pivot_wider(
    names_from = incentive2,
    values_from = abs,
    names_prefix = "abs_"
  ) %>%
  dplyr::mutate(across(starts_with("abs_"), ~ ifelse(is.na(.), 0, .))) %>%
  dplyr::mutate(
    rel_8 = round(abs_8 / sum(abs_8, na.rm = TRUE) * 100, 1),
    rel_11 = round(abs_11 / sum(abs_11, na.rm = TRUE) * 100, 1)
  ) %>%
  dplyr::select(participation, abs_11, rel_11, abs_8, rel_8) %>%
  knitr::kable(
    col.names = c(
      "",
      "Prepaid- + Postpaid (treatment group) (N)",
      "(%)",
      "Postpaid only (control group) (N)",
      "(%)"
    ),
    caption = "Participation in 2022"
  ) %>%
  print()

################################################################# 2022 END




############################################################ TABLE 1: 2023

experiment_data %>%
  dplyr::left_join( # get next wave's aapor codes
    bn_ref_hbrutto %>%
      dplyr::select(hid, haapor) %>%
      dplyr::rename(haapor_next = haapor),
    by = "hid"
  ) %>%
  dplyr::mutate(
    participation_next = case_when(
      haapor_next < 2000 | haapor_next %in% c(2353, 2354) ~ 1,
      haapor_next == 2111 ~ 2,
      haapor_next == 2351 ~ 3,
      !is.na(haapor_next) ~ 4,
      TRUE ~ 5
    ),
    participation_next = haven::labelled(participation_next,
      labels = c(
        "Participation (1.*, 2.353, 2.354)" = 1,
        "Panel drop-out (2.111)" = 2,
        "Temporary refusal (2.351)" = 3,
        "Other non-participation" = 4,
        "Not part of gross sample" = 5
      )
    ),
    participation_next = haven::as_factor(participation_next)
  ) %>%
  dplyr::filter(participation_next != "Not part of gross sample") %>%
  dplyr::group_by(participation_next, incentive2) %>%
  dplyr::summarise(abs = n(), .groups = "drop") %>%
  dplyr::ungroup() %>%
  tidyr::pivot_wider(
    names_from = incentive2,
    values_from = abs,
    names_prefix = "abs_"
  ) %>%
  dplyr::mutate(across(starts_with("abs_"), ~ ifelse(is.na(.), 0, .))) %>%
  dplyr::mutate(
    rel_8 = round(abs_8 / sum(abs_8, na.rm = TRUE) * 100, 1),
    rel_11 = round(abs_11 / sum(abs_11, na.rm = TRUE) * 100, 1)
  ) %>%
  dplyr::select(participation_next, abs_11, rel_11, abs_8, rel_8) %>%
  knitr::kable(
    col.names = c(
      "",
      "Prepaid- + Postpaid (treatment group) (N)",
      "(%)",
      "Postpaid only (control group) (N)",
      "(%)"
    ),
    caption = "Participation in 2023"
  ) %>%
  print()

################################################################# 2023 END




############### SHARE OF WHO PARTICIPATED IN 2023 FROM 2022'S PARTICIPANTS

help <- experiment_data %>%
  dplyr::filter(participation_d == 1) %>% # only participating hhs from 2022
  dplyr::left_join(bn_ref_hbrutto %>% # join next wave's info
                     dplyr::select(hid, haapor),
                   by = "hid") %>%
  dplyr::mutate(participation_next_d = ifelse(haapor.y < 2000 | haapor.y %in% c(2353, 2354), 1, 0))

table(help$participation_next_d, help$incentive2)

rm(help)

################################################################ SHARE END
