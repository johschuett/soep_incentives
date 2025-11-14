#################################################### FIELD COMPLETION PLOT

# get the point in time in which the households were realised
bm_ref_contact %>%
  dplyr::filter(rcl == 18) %>% # either hh or pe realised
  dplyr::mutate(
    con_year = as.integer(substr(kondat, 1, 4)),
    con_month = as.integer(substr(kondat, 6, 7)),
    con_day = as.integer(substr(kondat, 9, 10)),
    con_month = ifelse(con_year == 2023, con_month + 12, con_month),
    con_month = ifelse(con_day > 14, con_month + 0.5, con_month)
  ) %>%
  dplyr::group_by(hid) %>%
  dplyr::arrange(con_month, .by_group = TRUE) %>% # get the earliest date for any completed instrument in each household
  dplyr::distinct(hid, .keep_all = TRUE) %>%
  dplyr::rename(
    hh_con_month = con_month,
    hh_rcl = rcl
  ) %>%
  dplyr::select(hid, hh_con_month, hh_rcl) %>%
  dplyr::inner_join(experiment_data %>% dplyr::select(hid, incentive2), by = "hid") %>%
  dplyr::mutate(
    incentive2 = factor(incentive2),
    hh_con_month = factor(hh_con_month)
  ) %>%
  dplyr::group_by(incentive2, hh_con_month) %>%
  dplyr::summarise(hh_real_n = n(), .groups = "drop") %>%
  dplyr::group_by(incentive2) %>%
  dplyr::mutate(hh_real_cumsum = cumsum(hh_real_n)) %>%
  ggplot2::ggplot(aes(
    x = hh_con_month,
    y = hh_real_cumsum,
    color = incentive2,
    group = incentive2
  )) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_x_discrete(
    labels = c(
      "15.7", "1.8", "15.8", "1.9", "15.9", "1.10", "15.10",
      "1.11", "15.11", "1.12", "15.12", "1.1", "15.1"
    )
  ) +
  scale_color_manual(
    values = c("8" = "dodgerblue4", "11" = "darkorange1"),
    labels = c("8" = "Post-incentive", "11" = "Pre- and post-incentive")
  ) +
  guides(color = guide_legend(reverse = TRUE)) +
  labs(
    x = "Point in time 2022-2023 (day.month)",
    y = "Number of participating households",
    color = "Incentive strategy"
  ) +
  theme_minimal() +
  theme(
    text = element_text(size = 12),
    axis.text.x = element_text(angle = 0),
    legend.position = c(0.95, 0.05),  # bottom-right inside
    legend.justification = c("right", "bottom"),
    legend.background = element_rect(fill = "white", color = "white")
  )

################################################ FIELD COMPLETION PLOT END
