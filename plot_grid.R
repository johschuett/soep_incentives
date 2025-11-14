################################################### PLOT 1: HOUSEHOLD SIZE

count_data <- experiment_data %>%
  dplyr::filter(participation_d == 1) %>%
  dplyr::mutate(
    incentive_ordered = ifelse(incentive2 == 11, 1, 2),
    hhgr = factor(hhgr),
    incentive_ordered = factor(incentive_ordered)
  ) %>%
  dplyr::count(hhgr, incentive_ordered) %>%
  dplyr::group_by(incentive_ordered) %>%
  dplyr::mutate(relative_freq = n / sum(n)) %>%
  dplyr::ungroup()

p_val <- count_data %>%
  dplyr::select(hhgr, incentive_ordered, n) %>%
  tidyr::pivot_wider(names_from = incentive_ordered, values_from = n, values_fill = 0) %>%
  tibble::column_to_rownames("hhgr") %>%
  as.matrix() %>%
  chisq.test() %>%
  .$p.value %>%
  round(2)

p1 <- ggplot(count_data, aes(x = hhgr, y = relative_freq, fill = incentive_ordered)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) + # dodge for side-by-side bars
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
  geom_text(
    aes(
      label = paste0(round(relative_freq * 100), "%"), # show percentage
      y = relative_freq # position label at the top of each bar
    ),
    position = position_dodge(width = 0.9), # match bar dodge
    vjust = -0.5, # slightly above bar
    color = "black"
  ) +
  scale_fill_manual(
    name = "Incentive strategy",
    values = c("1" = "darkorange1", "2" = "dodgerblue4"),
    labels = c("1" = "Pre- and post-incentive", "2" = "Post-incentive")
  ) +
  labs(
    title = "HH size",
    subtitle = bquote("(" * italic(p) * " = " * .(p_val) * ")"),
    x = "",
    y = ""
  ) +
  scale_x_discrete(
    labels = c("1" = "1", "2" = "2-3", "3" = "4-5", "4" = "6+")
  ) +
  theme_minimal() +
  theme(
    text = element_text(size = 12),
    axis.text.x = element_text(angle = 0),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

############################################################### PLOT 1 END




################################################# PLOT 2: HOUSEHOLD INCOME
count_data <- experiment_data %>%
  dplyr::filter(participation_d == 1) %>%
  dplyr::left_join(bm_ref_hl %>% dplyr::select(hid, hlc0005_h), by = "hid") %>%
  dplyr::mutate(income_cat = case_when(
    is.na(hlc0005_h) | hlc0005_h < 0 ~ 4,
    hlc0005_h < 1400 ~ 1,
    hlc0005_h < 2600 ~ 2,
    TRUE ~ 3
  )) %>%
  dplyr::mutate(
    incentive_ordered = ifelse(incentive2 == 11, 1, 2),
    income_cat = factor(income_cat),
    incentive_ordered = factor(incentive_ordered)
  ) %>%
  dplyr::count(income_cat, incentive_ordered) %>%
  dplyr::group_by(incentive_ordered) %>%
  dplyr::mutate(relative_freq = n / sum(n)) %>%
  dplyr::ungroup()

p_val <- count_data %>%
  dplyr::select(income_cat, incentive_ordered, n) %>%
  tidyr::pivot_wider(names_from = incentive_ordered, values_from = n, values_fill = 0) %>%
  tibble::column_to_rownames("income_cat") %>%
  as.matrix() %>%
  chisq.test() %>%
  .$p.value %>%
  round(2)

p2 <- ggplot(count_data, aes(x = income_cat, y = relative_freq, fill = incentive_ordered)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) + # dodge for side-by-side bars
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
  geom_text(
    aes(
      label = paste0(round(relative_freq * 100), "%"), # show percentage
      y = relative_freq # position label at the top of each bar
    ),
    position = position_dodge(width = 0.9), # match bar dodge
    vjust = -0.5, # slightly above bar
    color = "black"
  ) +
  scale_fill_manual(
    name = "Incentive strategy",
    values = c("1" = "darkorange1", "2" = "dodgerblue4"),
    labels = c("1" = "Pre- and post-incentive", "2" = "Post-incentive")
  ) +
  labs(
    title = "HH income",
    subtitle = bquote("(" * italic(p) * " = " * .(p_val) * ")"),
    x = "",
    y = ""
  ) +
  scale_x_discrete(
    labels = c("1" = "Low", "2" = "Middle", "3" = "High", "4" = "Unknown")
  ) +
  theme_minimal() +
  theme(
    text = element_text(size = 12),
    axis.text.x = element_text(angle = 0),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

############################################################### PLOT 2 END




#################### PLOT 3: NO. HOUSEHOLD PARTICIPATION IN PREVIOUS WAVES

count_data <- experiment_data %>%
  dplyr::filter(participation_d == 1) %>%
  dplyr::mutate(
    incentive_ordered = ifelse(incentive2 == 11, 1, 2),
    number_waves = factor(number_waves),
    incentive_ordered = factor(incentive_ordered)
  ) %>%
  dplyr::count(number_waves, incentive_ordered) %>%
  dplyr::group_by(incentive_ordered) %>%
  dplyr::mutate(relative_freq = n / sum(n)) %>%
  dplyr::ungroup()

p_val <- count_data %>%
  dplyr::select(number_waves, incentive_ordered, n) %>%
  tidyr::pivot_wider(names_from = incentive_ordered, values_from = n, values_fill = 0) %>%
  tibble::column_to_rownames("number_waves") %>%
  as.matrix() %>%
  chisq.test() %>%
  .$p.value %>%
  round(2)

p3 <- ggplot(count_data, aes(x = number_waves, y = relative_freq, fill = incentive_ordered)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) + # dodge for side-by-side bars
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
  geom_text(
    aes(
      label = paste0(round(relative_freq * 100), "%"), # show percentage
      y = relative_freq # position label at the top of each bar
    ),
    position = position_dodge(width = 0.9), # match bar dodge
    vjust = -0.5, # slightly above bar
    color = "black"
  ) +
  scale_fill_manual(
    name = "Incentive strategy",
    values = c("1" = "darkorange1", "2" = "dodgerblue4"),
    labels = c("1" = "Pre- and post-incentive", "2" = "Post-incentive")
  ) +
  labs(
    title = "Number of waves HH participated",
    subtitle = bquote("(" * italic(p) * " = " * .(p_val) * ")"),
    x = "",
    y = ""
  ) +
  scale_x_discrete(
    labels = c("1" = "1", "2" = "2-3", "3" = "4-5", "4" = "6+")
  ) +
  theme_minimal() +
  theme(
    text = element_text(size = 12),
    axis.text.x = element_text(angle = 0),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

############################################################### PLOT 3 END




############################################# PLOT 4: STATUS PREVIOUS WAVE

count_data <- experiment_data %>%
  dplyr::filter(participation_d == 1) %>%
  dplyr::mutate(
    incentive_ordered = ifelse(incentive2 == 11, 1, 2),
    participation_lag_d = factor(participation_lag_d, levels = c("1", "0")),
    incentive_ordered = factor(incentive_ordered)
  ) %>%
  dplyr::count(participation_lag_d, incentive_ordered) %>%
  dplyr::group_by(incentive_ordered) %>%
  dplyr::mutate(relative_freq = n / sum(n)) %>%
  dplyr::ungroup()

p_val <- count_data %>%
  dplyr::select(participation_lag_d, incentive_ordered, n) %>%
  tidyr::pivot_wider(names_from = incentive_ordered, values_from = n, values_fill = 0) %>%
  tibble::column_to_rownames("participation_lag_d") %>%
  as.matrix() %>%
  chisq.test() %>%
  .$p.value %>%
  round(2)

p4 <- ggplot(count_data, aes(x = participation_lag_d, y = relative_freq, fill = incentive_ordered)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) + # dodge for side-by-side bars
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
  geom_text(
    aes(
      label = paste0(round(relative_freq * 100), "%"), # show percentage
      y = relative_freq # position label at the top of each bar
    ),
    position = position_dodge(width = 0.9), # match bar dodge
    vjust = -0.5, # slightly above bar
    color = "black"
  ) +
  scale_fill_manual(
    name = "Incentive strategy",
    values = c("1" = "darkorange1", "2" = "dodgerblue4"),
    labels = c("1" = "Pre- and post-incentive", "2" = "Post-incentive")
  ) +
  labs(
    title = "HH participated in previous wave",
    subtitle = bquote("(" * italic(p) * " = " * .(p_val) * ")"),
    x = "",
    y = ""
  ) +
  scale_x_discrete(
    labels = c("1" = "Yes", "0" = "No")
  ) +
  theme_minimal() +
  theme(
    text = element_text(size = 12),
    axis.text.x = element_text(angle = 0),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

############################################################### PLOT 4 END




################################################ PLOT 5: ANCHOR PERSON SEX

count_data <- experiment_data %>%
  dplyr::filter(participation_d == 1) %>%
  dplyr::mutate(incentive_ordered = ifelse(incentive2 == 11, 1, 2)) %>%
  dplyr::mutate(
    incentive_ordered = ifelse(incentive2 == 11, 1, 2),
    female = factor(female, levels = c("1", "0")),
    incentive_ordered = factor(incentive_ordered)
  ) %>%
  dplyr::count(female, incentive_ordered) %>%
  dplyr::group_by(incentive_ordered) %>%
  dplyr::mutate(relative_freq = n / sum(n)) %>%
  dplyr::ungroup()

p_val <- count_data %>%
  dplyr::select(female, incentive_ordered, n) %>%
  tidyr::pivot_wider(names_from = incentive_ordered, values_from = n, values_fill = 0) %>%
  tibble::column_to_rownames("female") %>%
  as.matrix() %>%
  chisq.test() %>%
  .$p.value %>%
  round(2)

p5 <- ggplot(count_data, aes(x = female, y = relative_freq, fill = incentive_ordered)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) + # dodge for side-by-side bars
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
  geom_text(
    aes(
      label = paste0(round(relative_freq * 100), "%"), # show percentage
      y = relative_freq # position label at the top of each bar
    ),
    position = position_dodge(width = 0.9), # match bar dodge
    vjust = -0.5, # slightly above bar
    color = "black"
  ) +
  scale_fill_manual(
    name = "Incentive strategy",
    values = c("1" = "darkorange1", "2" = "dodgerblue4"),
    labels = c("1" = "Pre- and post-incentive", "2" = "Post-incentive")
  ) +
  labs(
    title = "Anchor person gender",
    subtitle = bquote("(" * italic(p) * " = " * .(p_val) * ")"),
    x = "",
    y = ""
  ) +
  scale_x_discrete(
    labels = c("1" = "Female", "0" = "Male")
  ) +
  theme_minimal() +
  theme(
    text = element_text(size = 12),
    axis.text.x = element_text(angle = 0),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

############################################################### PLOT 5 END




################################################ PLOT 6: ANCHOR PERSON AGE

count_data <- experiment_data %>%
  dplyr::filter(participation_d == 1) %>%
  dplyr::mutate(incentive_ordered = ifelse(incentive2 == 11, 1, 2)) %>%
  dplyr::mutate(
    incentive_ordered = ifelse(incentive2 == 11, 1, 2),
    age_cat = factor(age_cat),
    incentive_ordered = factor(incentive_ordered)
  ) %>%
  dplyr::count(age_cat, incentive_ordered) %>%
  dplyr::group_by(incentive_ordered) %>%
  dplyr::mutate(relative_freq = n / sum(n)) %>%
  dplyr::ungroup()

p_val <- count_data %>%
  dplyr::select(age_cat, incentive_ordered, n) %>%
  tidyr::pivot_wider(names_from = incentive_ordered, values_from = n, values_fill = 0) %>%
  tibble::column_to_rownames("age_cat") %>%
  as.matrix() %>%
  chisq.test() %>%
  .$p.value %>%
  round(2)

p6 <- ggplot(count_data, aes(x = age_cat, y = relative_freq, fill = incentive_ordered)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) + # dodge for side-by-side bars
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
  geom_text(
    aes(
      label = paste0(round(relative_freq * 100), "%"), # show percentage
      y = relative_freq # position label at the top of each bar
    ),
    position = position_dodge(width = 0.9), # match bar dodge
    vjust = -0.5, # slightly above bar
    color = "black"
  ) +
  scale_fill_manual(
    name = "Incentive strategy",
    values = c("1" = "darkorange1", "2" = "dodgerblue4"),
    labels = c("1" = "Pre- and post-incentive", "2" = "Post-incentive")
  ) +
  labs(
    title = "Anchor person age",
    subtitle = bquote("(" * italic(p) * " = " * .(p_val) * ")"),
    x = "",
    y = ""
  ) +
  scale_x_discrete(
    labels = c("1" = "17-30", "2" = "31-40", "3" = "41-55", "4" = "56+")
  ) +
  theme_minimal() +
  theme(
    text = element_text(size = 12),
    axis.text.x = element_text(angle = 0),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

############################################################### PLOT 6 END




################################### PLOT 7: ANCHOR PERSON FORMAL EDUCATION

count_data <- experiment_data %>%
  dplyr::filter(participation_d == 1) %>%
  dplyr::left_join(
    ref_pgen %>%
      dplyr::group_by(pid) %>%
      dplyr::summarise(pgisced11 = max(pgisced11), .groups = "drop"),
    by = "pid"
  ) %>%
  dplyr::mutate(education = case_when(
    is.na(pgisced11) | pgisced11 < 0 ~ 4,
    pgisced11 < 3 ~ 1,
    pgisced11 < 5 ~ 2,
    TRUE ~ 3
  )) %>%
  dplyr::mutate(
    incentive_ordered = ifelse(incentive2 == 11, 1, 2),
    education = factor(education),
    incentive_ordered = factor(incentive_ordered)
  ) %>%
  dplyr::count(education, incentive_ordered) %>%
  dplyr::group_by(incentive_ordered) %>%
  dplyr::mutate(relative_freq = n / sum(n)) %>%
  dplyr::ungroup()

p_val <- count_data %>%
  dplyr::select(education, incentive_ordered, n) %>%
  tidyr::pivot_wider(names_from = incentive_ordered, values_from = n, values_fill = 0) %>%
  tibble::column_to_rownames("education") %>%
  as.matrix() %>%
  chisq.test() %>%
  .$p.value %>%
  round(2)

p7 <- ggplot(count_data, aes(x = education, y = relative_freq, fill = incentive_ordered)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) + # dodge for side-by-side bars
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
  geom_text(
    aes(
      label = paste0(round(relative_freq * 100), "%"), # show percentage
      y = relative_freq # position label at the top of each bar
    ),
    position = position_dodge(width = 0.9), # match bar dodge
    vjust = -0.5, # slightly above bar
    color = "black"
  ) +
  scale_fill_manual(
    name = "Incentive strategy",
    values = c("1" = "darkorange1", "2" = "dodgerblue4"),
    labels = c("1" = "Pre- and post-incentive", "2" = "Post-incentive")
  ) +
  labs(
    title = "Anchor person formal education",
    subtitle = bquote("(" * italic(p) * " = " * .(p_val) * ")"),
    x = "",
    y = ""
  ) +
  scale_x_discrete(
    labels = c("1" = "Low", "2" = "Middle", "3" = "High", "4" = "Unknown")
  ) +
  theme_minimal() +
  theme(
    text = element_text(size = 12),
    axis.text.x = element_text(angle = 0),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

############################################################### PLOT 7 END




################################## PLOT 8:  ANCHOR PERSON YEARS IN GERMANY

count_data <- experiment_data %>%
  dplyr::filter(participation_d == 1) %>%
  dplyr::left_join(
    bm_ref_ppathl %>%
      dplyr::filter(immiyear > 0) %>%
      dplyr::group_by(pid) %>%
      dplyr::arrange(desc(syear), .by_group = TRUE) %>%
      dplyr::distinct(pid, .keep_all = TRUE) %>%
      dplyr::select(pid, immiyear),
    by = "pid"
  ) %>%
  dplyr::mutate(
    years_ger = 2022 - immiyear,
    years_ger = case_when(
      is.na(years_ger) ~ 4,
      years_ger < 5 ~ 1,
      years_ger < 8 ~ 2,
      TRUE ~ 3
    )
  ) %>%
  dplyr::mutate(
    incentive_ordered = ifelse(incentive2 == 11, 1, 2),
    years_ger = factor(years_ger),
    incentive_ordered = factor(incentive_ordered)
  ) %>%
  dplyr::count(years_ger, incentive_ordered) %>%
  dplyr::group_by(incentive_ordered) %>%
  dplyr::mutate(relative_freq = n / sum(n)) %>%
  dplyr::ungroup()

p_val <- count_data %>%
  dplyr::select(years_ger, incentive_ordered, n) %>%
  tidyr::pivot_wider(names_from = incentive_ordered, values_from = n, values_fill = 0) %>%
  tibble::column_to_rownames("years_ger") %>%
  as.matrix() %>%
  chisq.test() %>%
  .$p.value %>%
  round(2)

p8 <- ggplot(count_data, aes(x = years_ger, y = relative_freq, fill = incentive_ordered)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) + # dodge for side-by-side bars
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
  geom_text(
    aes(
      label = paste0(round(relative_freq * 100), "%"), # show percentage
      y = relative_freq # position label at the top of each bar
    ),
    position = position_dodge(width = 0.9), # match bar dodge
    vjust = -0.5, # slightly above bar
    color = "black"
  ) +
  scale_fill_manual(
    name = "Incentive strategy",
    values = c("1" = "darkorange1", "2" = "dodgerblue4"),
    labels = c("1" = "Pre- and post-incentive", "2" = "Post-incentive")
  ) +
  labs(
    title = "Anchor person years in Germany",
    subtitle = bquote("(" * italic(p) * " = " * .(p_val) * ")"),
    x = "",
    y = ""
  ) +
  scale_x_discrete(
    labels = c("1" = "0-4", "2" = "5-7", "3" = "8+", "4" = "Unknown")
  ) +
  theme_minimal() +
  theme(
    text = element_text(size = 12),
    axis.text.x = element_text(angle = 0),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

rm(count_data, p_val)

############################################################### PLOT 8 END




############################################################ COMBINE PLOTS

# set to: width: 750, height: 870 when exporting
combined <- (p1 | p2) /
  (p3 | p4) /
  (p5 | p6) /
  (p7 | p8) +
  patchwork::plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

######################################################## COMBINE PLOTS END




############################################################## PUNR SHARES

experiment_data %>%
  dplyr::filter(participation_d == 1 & hhgr > 1) %>%
  dplyr::mutate(punr = befhpmax > pteil) %>%
  dplyr::group_by(factor(treatment)) %>%
  dplyr::summarise(punr = mean(punr) * 100)

########################################################## PUNR SHARES END
