# Appendix Figures A.4-A.7: unweighted racial-identity distributions.
CPS <- read_csv(file.path(datasets, "CPS_IAT_asian.csv"))

categorize_race_asian_focus <- function(race_code) {
  case_when(
    race_code %in% c(651) ~ "Asian Only",
    race_code %in% c(650, 652) ~ "Asian/Pacific Islander",
    race_code %in% c(803, 804, 809, 813) ~ "Asian + White/Pacific Islander",
    race_code %in% c(806, 808, 811, 812, 814, 815, 817, 818, 819) ~ "Asian + Other Races",
    race_code %in% c(100) ~ "White",
    race_code %in% c(200, 300, 700, 801, 802, 805, 807, 810, 816, 820, 830, 999) ~ "Other/Non-Asian Multiracial",
    TRUE ~ "Other"
  )
}

CPS <- CPS |>
  mutate(OneAsian = as.numeric(Grandparent_Type %in% c("AWWW", "WAWW", "WWAW", "WWWA")),
         TwoAsian = as.numeric(Grandparent_Type %in% c("AAWW", "AWAW", "AWWA", "WAAW", "WWAA", "WAWA")),
         ThreeAsian = as.numeric(Grandparent_Type %in% c("AAAW", "AAWA", "AWAA", "WAAA")),
         FourAsian = as.numeric(Grandparent_Type == "AAAA" & !is.na(Grandparent_Type)))

plot_identity_distribution <- function(dat, suffix) {
  shares <- dat |>
    count(race) |>
    mutate(race_category = categorize_race_asian_focus(race)) |>
    group_by(race_category) |>
    summarise(n = sum(n), .groups = "drop") |>
    mutate(percentage = n / sum(n) * 100) |>
    arrange(desc(n))

  plot <- ggplot(shares, aes(x = reorder(race_category, n), y = percentage)) +
    geom_col(fill = "steelblue", alpha = 0.8, width = 0.7) +
    coord_flip() +
    labs(x = "Race Category", y = "Percentage") +
    theme_customs() +
    theme(axis.text.y = element_text(size = 24),
          axis.text.x = element_text(size = 10),
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank()) +
    geom_text(aes(label = paste0(round(percentage, 1), "%")),
              hjust = -0.1, size = 4, fontface = "bold") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15)))

  ggsave(file.path(figures_wd, paste0("histogram_asian_american_race_", suffix, ".png")),
         plot = plot, width = 10, height = 6, units = "in")
}

samples <- list(
  aggregated = rep(TRUE, nrow(CPS)),
  firstgen = CPS$FirstGen_Asian == 1,
  secondgen = CPS$SecondGen_Asian == 1,
  secondgen_AA = CPS$SecondGen_Asian == 1 & CPS$AA_0bj == 1,
  secondgen_AW = CPS$SecondGen_Asian == 1 & CPS$AW_0bj == 1,
  secondgen_WA = CPS$SecondGen_Asian == 1 & CPS$WA_0bj == 1,
  thirdgen = CPS$ThirdGen_Asian == 1,
  thirdgen_oneasiangran = CPS$ThirdGen_Asian == 1 & CPS$OneAsian == 1,
  thirdgen_twoasiangran = CPS$ThirdGen_Asian == 1 & CPS$TwoAsian == 1,
  thirdgen_threeasiangran = CPS$ThirdGen_Asian == 1 & CPS$ThreeAsian == 1,
  thirdgen_fourasiangran = CPS$ThirdGen_Asian == 1 & CPS$FourAsian == 1
)
for (suffix in names(samples)) {
  plot_identity_distribution(CPS[which(samples[[suffix]]), ], suffix)
}
