# ==================================================
# LAB 5 PRACTICE
# Data Transformation, Visualization, and Tidying
# ==================================================

library(tidyverse)
library(ggplot2)
library(reshape2)
library(qcc)
library(RColorBrewer)

# --------------------------------------------------
# 1. MIDWEST DATA TRANSFORMATION
# --------------------------------------------------

data("midwest")

head(midwest)
glimpse(midwest)

unique(midwest$state)
table(midwest$state)

sort(table(midwest$state))
sort(table(midwest$state), decreasing = TRUE)

barplot(
  sort(table(midwest$state), decreasing = TRUE),
  main = "Number of Counties by State",
  xlab = "State",
  ylab = "Number of Counties"
)

state_counts <- midwest %>%
  select(state) %>%
  count(state) %>%
  arrange(desc(n))

state_counts

# Numeric analysis
glimpse(midwest$percblack)
length(midwest$percblack)
summary(midwest$percblack)

hist(
  midwest$percblack,
  main = "Distribution of Black Population Percentage",
  xlab = "Percent Black"
)

boxplot(
  midwest$percblack,
  main = "Black Population Percentage",
  ylab = "Percent Black"
)

high_percentage_counties <- midwest %>%
  filter(percblack > 10) %>%
  select(state, county, percblack) %>%
  arrange(desc(percblack))

high_percentage_counties

# --------------------------------------------------
# 2. HISTOGRAM DATA
# --------------------------------------------------

set.seed(1234)

df <- data.frame(
  sex = factor(rep(c("F", "M"), each = 200)),
  weight = round(
    c(
      rnorm(200, mean = 55, sd = 5),
      rnorm(200, mean = 65, sd = 5)
    )
  )
)

ggplot(df, aes(x = weight, fill = sex, color = sex)) +
  geom_histogram(
    position = "identity",
    alpha = 0.5,
    binwidth = 2
  ) +
  labs(
    title = "Weight Distribution by Sex",
    x = "Weight",
    y = "Count"
  ) +
  theme_minimal()

ggplot(df, aes(x = weight)) +
  geom_histogram(
    aes(y = after_stat(density)),
    color = "black",
    fill = "white",
    binwidth = 2
  ) +
  geom_density(alpha = 0.2, fill = "gray") +
  labs(
    title = "Histogram with Density Curve",
    x = "Weight",
    y = "Density"
  ) +
  theme_minimal()

# --------------------------------------------------
# 3. ACCESSIBLE SURVEY CHART
# --------------------------------------------------

survey <- data.frame(
  response = c(
    "Bored",
    "Not great",
    "OK",
    "Kind of interested",
    "Excited"
  ),
  percent = c(12, 6, 14, 30, 36)
)

survey <- survey %>%
  arrange(desc(percent)) %>%
  mutate(response = factor(response, levels = response))

ggplot(survey, aes(x = response, y = percent)) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = paste0(percent, "%")),
    vjust = -0.4
  ) +
  labs(
    title = "Survey Interest Levels",
    x = "Response",
    y = "Percent"
  ) +
  theme_classic() +
  theme(panel.grid = element_blank())

# --------------------------------------------------
# 4. PARETO CHART
# --------------------------------------------------

favorite_data <- data.frame(
  favorite = c("A", "B", "C", "D", "E", "F"),
  count = c(140, 97, 58, 32, 17, 6)
)

names(favorite_data$count) <- favorite_data$favorite

pareto.chart(
  favorite_data$count,
  main = "Pareto Chart for Favorite Cereal Brands"
)

# --------------------------------------------------
# 5. ANNOTATED GRAPH
# --------------------------------------------------

company_data <- data.frame(
  company = c(
    "NEC", "Tech Mahindra", "DXC Technology",
    "Gerpact", "EXL", "NTTDATA",
    "HCL Technologies", "Wipro", "Atos",
    "Infosys", "Cognizant", "Capgemini",
    "TCS", "IBM", "PwC", "KPMG",
    "Accenture", "EY", "Deloitte"
  ),
  x = c(
    4.3, 4.0, 2.2, 5.2, 6.0,
    4.0, 3.0, 4.0, 4.5, 5.1,
    5.5, 6.5, 6.5, 7.5, 5.5,
    7.1, 7.2, 8.5, 7.7
  ),
  y = c(
    3.0, 3.8, 3.8, 4.0, 3.0,
    5.8, 5.8, 6.8, 6.8, 7.2,
    6.5, 7.0, 7.5, 7.0, 7.5,
    7.5, 8.0, 8.0, 8.5
  )
)

ggplot(company_data, aes(x = x, y = y)) +
  geom_point(size = 3) +
  geom_text(
    aes(label = company),
    nudge_x = 0.15,
    nudge_y = -0.15,
    size = 3
  ) +
  geom_hline(yintercept = 5) +
  geom_vline(xintercept = 5) +
  annotate("text", x = 2.5, y = 9, label = "CHALLENGERS") +
  annotate("text", x = 7.5, y = 9, label = "LEADERS") +
  annotate("text", x = 2.5, y = 0.7, label = "NICHE PLAYERS") +
  annotate("text", x = 7.5, y = 0.7, label = "VISIONARIES") +
  coord_cartesian(
    xlim = c(0.5, 9),
    ylim = c(0.5, 9.5)
  ) +
  theme_minimal()

# --------------------------------------------------
# 6. EXPORTING
# --------------------------------------------------

write.csv(
  company_data,
  "mymagicdata.csv",
  row.names = FALSE
)

pdf("my_plot.pdf")

set.seed(1234)
plot(rnorm(20))

dev.off()

# --------------------------------------------------
# 7. MANUAL DATA ENTRY
# --------------------------------------------------

myData <- data.frame(
  state = c("NY", "TN", "FL", "CA"),
  color = c("blue", "red", "red", "blue")
)

myData

