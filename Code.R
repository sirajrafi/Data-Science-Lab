install.packages("tidyverse")
install.packages("corrplot")
install.packages("GGally")

library(tidyverse)
library(corrplot)
library(GGally)

df <- read.csv("Sleep_health_and_lifestyle_dataset.csv")

colnames(df) <- make.names(colnames(df))

head(df)

df <- distinct(df)

df$Sleep.Disorder[is.na(df$Sleep.Disorder)] <- "None"

cat("===== MISSING VALUES =====\n")
colSums(is.na(df))

cat("===== STRUCTURE =====\n")
str(df)

cat("===== SUMMARY =====\n")
summary(df)


theme_set(
  theme_minimal() +
    theme(panel.border = element_rect(color = "black", fill = NA, size = 1))
)

ggplot(df, aes(x = Sleep.Duration)) +
  geom_histogram(bins = 20, fill = "skyblue", color = "black") +
  ggtitle("Distribution of Sleep Duration") +
  xlab("Sleep Duration (hours)") +
  ylab("Count")

ggplot(df, aes(x = Quality.of.Sleep)) +
  geom_histogram(bins = 20, fill = "lightgreen", color = "black") +
  ggtitle("Distribution of Quality of Sleep") +
  xlab("Quality of Sleep") +
  ylab("Count")

ggplot(df, aes(x = Daily.Steps)) +
  geom_histogram(bins = 20, fill = "orange", color = "black") +
  ggtitle("Distribution of Daily Steps") +
  xlab("Daily Steps") +
  ylab("Count")


ggplot(df, aes(x = Sleep.Duration, y = Stress.Level)) +
  geom_point(shape = 21, fill = "red", color = "black") +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  ggtitle("Sleep Duration vs Stress Level") +
  xlab("Sleep Duration (hours)") +
  ylab("Stress Level")

ggplot(df, aes(x = Physical.Activity.Level, y = Sleep.Duration)) +
  geom_point(shape = 21, fill = "blue", color = "black") +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  ggtitle("Physical Activity vs Sleep Duration") +
  xlab("Physical Activity Level") +
  ylab("Sleep Duration (hours)")


ggplot(df, aes(x = Gender, y = Sleep.Duration, fill = Gender)) +
  geom_boxplot(color = "black") +
  ggtitle("Sleep Duration by Gender")

ggplot(df, aes(x = BMI.Category, y = Sleep.Duration, fill = BMI.Category)) +
  geom_boxplot(color = "black") +
  ggtitle("Sleep Duration by BMI Category")


ggplot(df, aes(x = Gender, fill = Gender)) +
  geom_bar(color = "black") +
  ggtitle("Gender Distribution")

ggplot(df, aes(x = Sleep.Disorder, fill = Sleep.Disorder)) +
  geom_bar(color = "black") +
  ggtitle("Sleep Disorder Distribution")


numeric_df <- df %>%
  select(Age, Sleep.Duration, Quality.of.Sleep,
         Physical.Activity.Level, Stress.Level,
         Heart.Rate, Daily.Steps)

cor_matrix <- cor(numeric_df)

corrplot(cor_matrix,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         number.digits = 2,
         col = colorRampPalette(c("red", "white", "blue"))(200),
         tl.col = "black",
         tl.srt = 45)


ggpairs(numeric_df)
