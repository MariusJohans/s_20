
##=============================================================================
##
## This code was written in  RStudio 2022.07.1+554 "Spotted Wakerobin"
## release. Functions and package compatibility may be subject to
## change.
##
##=============================================================================

## Libraries
pkgs <- c(
          "foreign","readr","lavaan","semPlot","psych","apaTables","memisc",
          "car","readxl","knitr","e1071","effsize","ltm","mice",
          "naniar","finalfit","writexl","semTools","MASS","simsem","simr",
          "ordinal","dplyr","tidyr","Hmisc","weights","ggplot2", "dplyr"
          )
for (p in pkgs) {
  if (!require(p, character.only = TRUE)) {
    install.packages(p)
    library(p, character.only = TRUE)
    }
  }

## Load data
Data <- read_excel("Data.xlsx", col_names = TRUE)

##=============================================================================
##
## Karakterfordeling, kji-kvadrat, ...
##
##=============================================================================

fag_data <- Data %>% 
  filter(Course == "STAT101")

ggplot(fag_data, aes(x = factor(Grade_num), y = Proportion, fill = Sex)) +
  geom_col(position = "dodge", color = "black", alpha = 0.7) +
  scale_fill_manual(values = c("M" = "darkorange", "F" = "cyan4"),
                    labels = c("M" = "Male", "F" = "Female")) +
  scale_x_discrete(
    name   = "Grade",
    labels = c("1"="F", "2"="E", "3"="D", "4"="C", "5"="B", "6"="A")
    ) +
  theme_minimal(base_size = 14) +
  theme(panel.grid.major.x = element_blank(),
        panel.grid.minor   = element_blank(),
        axis.line = element_line(color = "black"),
        legend.position = "top",
        legend.title = element_blank()) +
  facet_wrap(~Year, ncol = 1)

## Modeller og tester
mean_by_gender_all <- fag_data %>%
  group_by(Sex) %>%
  summarise(
    Snitt = weighted.mean(Grade_num, `Number of students`), 
    .groups = "drop"
    )
print(mean_by_gender_all)

## Weighted t-test
t_gender <- wtd.t.test(
  x = fag_data$Grade_num[fag_data$Sex == "M"],
  y = fag_data$Grade_num[fag_data$Sex == "F"],
  weight  = fag_data$`Number of students`[fag_data$Sex == "M"],
  weighty = fag_data$`Number of students`[fag_data$Sex == "F"]
  )
print(t_gender)

tab_kjonn_all <- xtabs(`Number of students` ~ Sex + Grade_num, data = fag_data)
chi_kjonn_all <- chisq.test(tab_kjonn_all)
print(chi_kjonn_all)

m1 <- clm(ordered(Grade_num) ~ Sex + factor(Year),
          data = fag_data,
          weights = fag_data$`Number of students`)
summary(m1)

m1 <- clm(ordered(Grade_num) ~ Sex,
          data = fag_data,
          weights = fag_data$`Number of students`)
summary(m1)

##=============================================================================
##
## Plots
##
##=============================================================================

df <- Data %>% 
  filter(Course == "STAT101")
df_sum <- df %>%
  group_by(Sex, Grade, Grade_num) %>%
  summarise(n = sum(`Number of students`), .groups = "drop")
means <- df_sum %>%
  group_by(Sex) %>%
  summarise(
    mean_grade = weighted.mean(Grade_num, n),
    .groups = "drop"
  )

p1 <- ggplot(means, aes(x = Sex, y = mean_grade)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(mean_grade, 2)), vjust = -0.5, size = 4) +
  labs(
    title = "Mean grade by gender",
    x = "Gender",
    y = "Mean grade (A = 6, F = 1)"
  ) +
  ylim(0, 6) +
  theme_minimal(base_size = 12)

df_prop <- df_sum %>%
  group_by(Sex) %>%
  mutate(prop = n / sum(n))

p2 <- ggplot(df_prop, aes(x = Grade, y = prop, fill = Sex)) +
  geom_col(position = "dodge") +
  labs(
    title = "Grade distributions by gender",
    x = "Grade",
    y = "Proportion"
  ) +
  theme_minimal(base_size = 12)

library(patchwork)

figure <- p1 + p2 + plot_annotation(
  title = "The same data, two perspectives",
  subtitle = "Mean comparison suggests no difference, while distributions reveal clear divergence"
)

figure

##=============================================================================
##
## Plots 2.0
##
##=============================================================================

mean_df <- df_sum %>%
  group_by(Sex) %>%
  summarise(
    N = sum(n),
    mean = weighted.mean(Grade_num, n),
    var = Hmisc::wtd.var(Grade_num, weights = n),
    se = sqrt(var / N),
    lower = mean - 1.96 * se,
    upper = mean + 1.96 * se,
    .groups = "drop"
  )

p1 <- ggplot(mean_df, aes(x = Sex, y = mean)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(mean, 2)), vjust = -0.7, size = 4) +
  labs(
    title = "Mean grade by gender",
    x = "Gender",
    y = "Mean grade (A = 6, F = 1)"
  ) +
  ylim(0, 6) +
  theme_minimal(base_size = 12)

figure <- p1 + p2 + plot_annotation(
  title = "The same data, two perspectives",
  subtitle = "Mean comparison suggests no difference, while distributions reveal clear divergence"
)

figure

##=============================================================================
##
## Plots 3.0
##
##=============================================================================

mean_df <- df_sum %>%
  group_by(Sex) %>%
  summarise(
    N = sum(n),
    mean = weighted.mean(Grade_num, n),
    q25 = Hmisc::wtd.quantile(Grade_num, weights = n, probs = 0.25),
    q50 = Hmisc::wtd.quantile(Grade_num, weights = n, probs = 0.50),
    q75 = Hmisc::wtd.quantile(Grade_num, weights = n, probs = 0.75),
    .groups = "drop"
  )

p1 <- ggplot(mean_df, aes(x = Sex, y = mean, fill = Sex)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  
  # Median marker
  geom_point(aes(y = q50), size = 3, shape = 21, fill = "white", stroke = 1.2) +
  
  # IQR line
  geom_linerange(aes(ymin = q25, ymax = q75), size = 1.2) +
  
  geom_text(aes(label = round(mean, 2)), vjust = -0.8, size = 4) +
  
  labs(
    title = "Mean grade by gender",
    # subtitle = "Means differ, but not statistically significant (Welch t-test, p = 0.21)",
    x = "Gender",
    y = "Grade (A = 6, F = 1)"
  ) +
  
  scale_y_continuous(breaks = 1:6, limits = c(1, 6)) +
  
  scale_fill_manual(values = c(
    "F" = "#4C72B0",  # muted blue
    "M" = "#DD8452"   # muted orange
  )) +
  
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

p2 <- ggplot(df_sum, aes(x = Sex, y = n, fill = factor(Grade_num))) +
  geom_col(position = "fill", width = 0.6) +
  
  labs(
    title = "Distribution of grades by gender",
    x = "Gender",
    y = "Proportion",
    fill = "Grade"
  ) +
  
  scale_fill_brewer(palette = "Blues", direction = -1) +
  
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

p2 <- ggplot(df_sum, aes(x = factor(Grade_num), y = n, fill = Sex)) +
  geom_col(position = "dodge") +
  
  labs(
    title = "Grade distributions by gender",
    x = "Grade (F - A)",
    y = "Number of students"
  ) +
  scale_x_discrete(labels = c("1"="F", "2"="E", "3"="D", "4"="C", "5"="B", "6"="A")) +
  
  scale_fill_manual(values = c(
    "F" = "#4C72B0",
    "M" = "#DD8452"
  )) +
  
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold")
  )

library(patchwork)

p1 + p2 + plot_annotation(tag_levels = "A")

##=============================================================================
##
## Formal checks / bootstrapping
##
##=============================================================================

set.seed(123)

boot_means <- replicate(2000, {
  sample_data <- df_raw %>% sample_n(nrow(df_raw), replace = TRUE)
  sample_data %>%
    group_by(Sex) %>%
    summarise(mean = mean(Grade_num)) %>%
    pull(mean)
})

boot_df <- data.frame(
  mean = c(boot_means[1, ], boot_means[2, ]),
  Sex = rep(c("F", "M"), each = 2000)
)

ggplot(boot_df, aes(x = mean)) +
  geom_density(fill = "grey70") +
  facet_wrap(~Sex) +
  theme_minimal()

##=============================================================================
##
## END
##
##=============================================================================