# Appendix Figure A.13: state Asian population share and anti-Asian bias.

CPS_IAT <- read_csv(file.path(datasets,"CPS_IAT_asian.csv")) |>
  group_by(statefip, year) |>
  summarise(MeanAsian = mean(frac_asian, na.rm = T),
            lw_index  = mean(lw_index, na.rm = T)) |>
  rename(value = lw_index)

# Plot Asians

ggplot(CPS_IAT |> filter(year>=2015), aes(value, MeanAsian, frame = year)) +
  geom_point() +
  geom_label_repel(
    data = CPS_IAT |> filter(year== 2021 & statefip %in% c(35, 48, 6, 33, 46, 25, 4, 24, 15, 12, 55, 11, 44)),
    aes(value, MeanAsian, label = fips(statefip, to = "Abbreviation")),
    nudge_x = 0.005, nudge_y = 0.005
  ) +
  labs(
       x = "Bias",
       y = "Proportion Asian") +
  theme_customs()
ggsave(file.path(figures_wd,"scatter-plot-bias-Asian-great2015.png"), width = 10, height = 6, units = "in")

# less than 2015

ggplot(CPS_IAT |> filter(year<2015), aes(value, MeanAsian, frame = year)) +
  geom_point() +
  geom_label_repel(
    data = CPS_IAT |> filter(year== 2008 &  statefip %in% c(35, 48, 6, 33, 46, 25, 4, 24, 15, 12, 55, 11, 44)),
    aes(value, MeanAsian, label = fips(statefip, to = "Abbreviation")),
    nudge_x = 0.005, nudge_y = 0.005
  ) +
  labs(
       x = "Bias",
       y = "Proportion Asian") +
  theme_customs()
ggsave(file.path(figures_wd,"scatter-plot-bias-Asian-less2015.png"), width = 10, height = 6, units = "in")
