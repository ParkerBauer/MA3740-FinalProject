# The Statisticians
# Education, Age, Sex, and Industry in the US Labor Market
# Parker Bauer and George Winn
# Analysis program.
# Run prep.R first so data/unemployment.csv and data/earnings.csv exist.
# Figures are saved to figures and summary tables to tables.

library(tidyverse)
library(car)

dir.create("figures", showWarnings = FALSE)
dir.create("tables", showWarnings = FALSE)

# n, mean, and sd of y within groups
summ = function(df, y, ...) {
  df |>
    group_by(...) |>
    summarise(n = n(), mean = mean({{ y }}), sd = sd({{ y }}), .groups = "drop")
}

# saves a plot as a png in figures
save_fig = function(p, name, w = 6.5, h = 4) {
  ggsave(file.path("figures", paste0(name, ".png")), p, width = w, height = h, dpi = 300)
  p
}

# saves a table as a csv in tables
save_tab = function(df, name) {
  write.csv(df, file.path("tables", paste0(name, ".csv")), row.names = FALSE)
  df
}

# tukey results as a data frame
tukey_tab = function(fit, term) {
  tk = TukeyHSD(fit, term)[[term]]
  tibble(Comparison = rownames(tk), Diff = tk[, "diff"], Lower = tk[, "lwr"],
         Upper = tk[, "upr"], PAdj = tk[, "p adj"])
}

# normal qq plot and residuals vs fitted plot for a model
resid_plots = function(fit, name, label, units) {
  d = tibble(Fitted = fitted(fit), Resid = resid(fit))
  qq = ggplot(d, aes(sample = Resid)) +
    stat_qq(colour = "grey40", alpha = 0.6) +
    stat_qq_line() +
    labs(title = paste("Normal Q-Q Plot of Residuals,", label),
         x = "Theoretical Quantiles", y = paste0("Residual (", units, ")")) +
    theme_bw()
  rvf = ggplot(d, aes(Fitted, Resid)) +
    geom_point(colour = "grey40", alpha = 0.6) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    labs(title = paste("Residuals Versus Fitted Values,", label),
         x = paste0("Fitted Value (", units, ")"), y = paste0("Residual (", units, ")")) +
    theme_bw()
  save_fig(qq, paste0(name, "_qq"))
  save_fig(rvf, paste0(name, "_rvf"))
}

# true for months inside an NBER recession
in_recession = function(d) {
  (d >= as.Date("2001-03-01") & d <= as.Date("2001-11-01")) |
    (d >= as.Date("2007-12-01") & d <= as.Date("2009-06-01")) |
    (d >= as.Date("2020-02-01") & d <= as.Date("2020-04-01"))
}

# load data
unemp = read.csv("data/unemployment.csv", quote = "\"") |> mutate(Date = as.Date(Date))
earn = read.csv("data/earnings.csv", quote = "\"") |> mutate(Date = as.Date(Date))

edu_levels = c("Less than high school", "High school graduate",
               "Some college or associate degree", "Bachelor's degree or higher")

# education vs unemployment
edu = unemp |>
  filter(Grouping == "Education") |>
  mutate(Education = factor(Level, levels = edu_levels))

edu_summ = summ(edu, UnempRate, Education) |> save_tab("table1_education_summary")
print(edu_summ)

p = ggplot(edu, aes(Education, UnempRate)) +
  geom_boxplot(fill = "grey80") +
  scale_x_discrete(labels = function(x) str_wrap(x, 15)) +
  labs(title = "Monthly Unemployment Rate by Educational Attainment",
       x = "Educational Attainment (Ages 25 and Over)", y = "Unemployment Rate (%)") +
  theme_bw()
save_fig(p, "fig1_education_boxplot")

p = ggplot(edu, aes(Date, UnempRate, linetype = Education)) +
  geom_line() +
  labs(title = "Unemployment Rate by Educational Attainment, 1992 to 2021",
       x = "Year", y = "Unemployment Rate (%)", linetype = "Education") +
  theme_bw() +
  theme(legend.position = "bottom", legend.direction = "vertical")
save_fig(p, "fig2_education_time", h = 5)

fit_edu = aov(UnempRate ~ Education, data = edu)
summary(fit_edu)

# The equal variance assumption is checked with Levene's test.
# Welch's ANOVA does not need equal variances.
leveneTest(UnempRate ~ Education, data = edu)
oneway.test(UnempRate ~ Education, data = edu, var.equal = FALSE)

tukey_tab(fit_edu, "Education") |> save_tab("table2_education_tukey") |> print()
resid_plots(fit_edu, "fig3_education", "Education ANOVA", "Percentage Points")

# ages 20 to 24 over time
youth = unemp |>
  filter(Level == "Ages 20 to 24") |>
  mutate(Time = Year + (Month - 1) / 12,
         Period = factor(if_else(in_recession(Date), "Recession", "Expansion")))

youth_summ = summ(youth, UnempRate, Period) |> save_tab("table3_youth_summary")
print(youth_summ)

rec = tibble(start = as.Date(c("2001-03-01", "2007-12-01", "2020-02-01")),
             end = as.Date(c("2001-11-01", "2009-06-01", "2020-04-01")))

p = ggplot(youth, aes(Date, UnempRate)) +
  geom_rect(data = rec, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = "grey85") +
  geom_line() +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, colour = "black",
              linetype = "dashed", fill = "grey60") +
  labs(title = "Unemployment Rate for Ages 20 to 24, 1992 to 2021",
       subtitle = "Shaded bands mark NBER recessions, dashed line is the least squares fit",
       x = "Year", y = "Unemployment Rate (%)") +
  theme_bw()
save_fig(p, "fig4_youth_time")

fit_youth = lm(UnempRate ~ Time, data = youth)
summary(fit_youth)
confint(fit_youth)
resid_plots(fit_youth, "fig5_youth", "Ages 20 to 24 Regression", "Percentage Points")

# Monthly residuals are not independent.
# The autocorrelation plot shows how strongly each month depends on earlier months.
ac = acf(resid(fit_youth), lag.max = 36, plot = FALSE)
p = tibble(Lag = ac$lag[-1], ACF = ac$acf[-1]) |>
  ggplot(aes(Lag, ACF)) +
  geom_col(fill = "grey60", width = 0.6) +
  geom_hline(yintercept = c(-1, 1) * 1.96 / sqrt(nrow(youth)), linetype = "dashed") +
  labs(title = "Autocorrelation of Regression Residuals, Ages 20 to 24",
       x = "Lag (Months)", y = "Autocorrelation") +
  theme_bw()
save_fig(p, "fig6_youth_acf")

p = ggplot(youth, aes(Period, UnempRate)) +
  geom_boxplot(fill = "grey80") +
  labs(title = "Unemployment Rate for Ages 20 to 24 by Economic Period",
       x = "Economic Period", y = "Unemployment Rate (%)") +
  theme_bw()
save_fig(p, "fig7_youth_period_boxplot")

t.test(UnempRate ~ Period, data = youth, var.equal = FALSE)

p = ggplot(youth, aes(sample = UnempRate)) +
  stat_qq(colour = "grey40", alpha = 0.6) +
  stat_qq_line() +
  facet_wrap(~ Period, scales = "free_y") +
  labs(title = "Normal Q-Q Plots of Unemployment Rate by Economic Period",
       x = "Theoretical Quantiles", y = "Unemployment Rate (%)") +
  theme_bw()
save_fig(p, "fig8_youth_period_qq")

# supersector vs hourly earnings
# Only full calendar years 2007 to 2020 are used so every cell has 12 months.
earn_fit = earn |>
  filter(Year >= 2007, Year <= 2020) |>
  mutate(Supersector = fct_reorder(Supersector, HourlyEarnings),
         YearF = factor(Year))

summ(earn_fit, HourlyEarnings, Supersector) |> save_tab("table4_earnings_supersector") |> print()
summ(earn_fit, HourlyEarnings, YearF) |> save_tab("table5_earnings_year") |> print()
summ(earn_fit, HourlyEarnings, Supersector, YearF) |> save_tab("table6_earnings_cells")

p = ggplot(earn_fit, aes(Supersector, HourlyEarnings)) +
  geom_boxplot(fill = "grey80") +
  coord_flip() +
  labs(title = "Average Hourly Earnings by Industry Supersector, 2007 to 2020",
       x = "Industry Supersector", y = "Average Hourly Earnings (Dollars)") +
  theme_bw()
save_fig(p, "fig9_earnings_supersector_boxplot")

p = ggplot(earn_fit, aes(YearF, HourlyEarnings)) +
  geom_boxplot(fill = "grey80") +
  labs(title = "Average Hourly Earnings by Year, All Supersectors",
       x = "Year", y = "Average Hourly Earnings (Dollars)") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
save_fig(p, "fig10_earnings_year_boxplot")

p = earn_fit |>
  group_by(Supersector, Year) |>
  summarise(Mean = mean(HourlyEarnings), .groups = "drop") |>
  mutate(Supersector = fct_rev(Supersector)) |>
  ggplot(aes(Year, Mean, group = Supersector)) +
  geom_line(colour = "grey40") +
  geom_point(aes(shape = Supersector)) +
  scale_shape_manual(values = c(0, 1, 2, 5, 6, 4, 15, 16, 17, 18)) +
  labs(title = "Interaction Plot of Mean Hourly Earnings, Supersector by Year",
       x = "Year", y = "Mean Hourly Earnings (Dollars)", shape = "Supersector") +
  theme_bw()
save_fig(p, "fig11_earnings_interaction", h = 5)

fit_earn = aov(HourlyEarnings ~ Supersector * YearF, data = earn_fit)
summary(fit_earn)
leveneTest(HourlyEarnings ~ Supersector * YearF, data = earn_fit)
tukey_tab(fit_earn, "Supersector") |> save_tab("table7_earnings_tukey") |> print(n = Inf)
resid_plots(fit_earn, "fig12_earnings", "Earnings ANOVA", "Dollars")

# Earnings tend to vary more in higher paying supersectors.
# The same model on the log scale is fit as a check on the equal variance assumption.
fit_earn_log = aov(log(HourlyEarnings) ~ Supersector * YearF, data = earn_fit)
summary(fit_earn_log)
leveneTest(log(HourlyEarnings) ~ Supersector * YearF, data = earn_fit)
resid_plots(fit_earn_log, "fig13_earnings_log", "Log Earnings ANOVA", "Log Dollars")

# sex vs unemployment
sex = unemp |>
  filter(Grouping == "Sex") |>
  select(Date, Level, UnempRate) |>
  pivot_wider(names_from = Level, values_from = UnempRate) |>
  mutate(Diff = Men - Women)

sex_summ = sex |>
  pivot_longer(c(Men, Women, Diff), names_to = "Group", values_to = "Rate") |>
  summ(Rate, Group) |>
  save_tab("table8_sex_summary")
print(sex_summ)

p = unemp |>
  filter(Grouping == "Sex") |>
  ggplot(aes(Date, UnempRate, linetype = Level)) +
  geom_line() +
  labs(title = "Unemployment Rate for Men and Women, 1992 to 2021",
       x = "Year", y = "Unemployment Rate (%)", linetype = "Sex") +
  theme_bw() +
  theme(legend.position = "bottom")
save_fig(p, "fig14_sex_time")

p = ggplot(sex, aes(Date, Diff)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line() +
  labs(title = "Difference in Unemployment Rate, Men Minus Women",
       x = "Year", y = "Difference (Percentage Points)") +
  theme_bw()
save_fig(p, "fig15_sex_diff_time")

t.test(sex$Men, sex$Women, paired = TRUE)

p = ggplot(sex, aes(sample = Diff)) +
  stat_qq(colour = "grey40", alpha = 0.6) +
  stat_qq_line() +
  labs(title = "Normal Q-Q Plot of Monthly Differences, Men Minus Women",
       x = "Theoretical Quantiles", y = "Difference (Percentage Points)") +
  theme_bw()
save_fig(p, "fig16_sex_diff_qq")