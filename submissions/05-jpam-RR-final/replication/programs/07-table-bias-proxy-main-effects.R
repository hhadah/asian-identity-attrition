# Main Table 2: Asian identification by respondent and parental configuration.

CPS_IAT <- read_csv(file.path(datasets,"CPS_IAT_asian.csv")) |>
  filter(SecondGen_Asian == 1) |>
  rename(value = lw_index)
# mean Asian for
# mother as proxy

mother_proxy_mean <- CPS_IAT |>
  filter(Proxy == "Mother") |>
  summarise(mean(Asian, na.rm = T))

mother_proxy_mean_by <- CPS_IAT |>
  filter(Proxy == "Mother") |>
  group_by(ParentType2) |>
  summarise(mean(Asian, na.rm = T))

# mean Asian for
# father as proxy

father_proxy_mean <- CPS_IAT |>
  filter(Proxy == "Father") |>
  summarise(mean(Asian, na.rm = T))

father_proxy_mean_by <- CPS_IAT |>
  filter(Proxy == "Father") |>
  group_by(ParentType2) |>
  summarise(mean(Asian, na.rm = T))

# mean Asian for
# self

self_mean <- CPS_IAT |>
  filter(Proxy == "Self") |>
  summarise(mean(Asian, na.rm = T))

self_mean_by <- CPS_IAT |>
  filter(Proxy == "Self") |>
  group_by(ParentType2) |>
  summarise(mean(Asian, na.rm = T))

# mean Asian for
# other proxy

others_proxy_mean <- CPS_IAT |>
  filter(Proxy == "Other") |>
  summarise(mean(Asian, na.rm = T))

others_proxy_mean_by <- CPS_IAT |>
  filter(Proxy == "Other") |>
  group_by(ParentType2) |>
  summarise(mean(Asian, na.rm = T))

### Table

first_col <- c("Proxy:",
               "Mother",
               "Father",
               "Self",
               "Others"
)

second_col <- c("",
                round(mother_proxy_mean[[1]], digits = 2),
                round(father_proxy_mean[[1]], digits = 2),
                round(self_mean[[1]], digits = 2),
                round(others_proxy_mean[[1]], digits = 2))

third_col <- c("",
  round(mother_proxy_mean_by[[1,2]], digits = 2),
  round(father_proxy_mean_by[[1,2]], digits = 2),
  round(self_mean_by[[1,2]], digits = 2),
  round(others_proxy_mean_by[[1,2]], digits = 2))

fourth_col <- c("",
  round(mother_proxy_mean_by[[2,2]], digits = 2),
  round(father_proxy_mean_by[[2,2]], digits = 2),
  round(self_mean_by[[2,2]], digits = 2),
  round(others_proxy_mean_by[[2,2]], digits = 2))

fifth_col <- c("",
  round(mother_proxy_mean_by[[3,2]], digits = 2),
  round(father_proxy_mean_by[[3,2]], digits = 2),
  round(self_mean_by[[3,2]], digits = 2),
  round(others_proxy_mean_by[[3,2]], digits = 2))

Table_cols <- cbind(first_col, second_col, third_col, fourth_col, fifth_col)

colnames(Table_cols) <- c("Parents Type",
                          "All",
                          "Asian-Asian",
                          "Asian-White",
                          "White-Asian")

knitr::kable(Table_cols, "latex", valign = 'c',
             booktabs = T,
             caption = "Main Effect of Proxy on Second-Generation's Asian Self-identification \\label{tab:hispbyproxy}") %>%
  column_spec(1, bold = T) %>%
  kable_classic(full_width = F) %>%
  kable_styling(bootstrap_options = c("hover", "condensed", "responsive"), latex_options = c("HOLD_position"), full_width = FALSE,  font_size = 12) |>
  add_indent(c(2:5)) |>
  footnote(number = c("The samples include children ages 17 and below who live in intact families. A proxy is the person that answered the Current Population Survey questionnaire.",
                      "Data source is the 2004--2021 Current Population Survey."),
           footnote_as_chunk = FALSE, escape = FALSE, threeparttable = TRUE) |>
  save_kable(file.path(tables_wd,"maineffect-proxy.tex"))
