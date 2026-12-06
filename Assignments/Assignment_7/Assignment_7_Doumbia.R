library(tidyverse)

# Assignment 7 - Ousmane Doumbia

# 1. Import and inspect the data
religions <- read_csv("Utah_Religions_by_County.csv")

glimpse(religions)
summary(religions)

# 2. Clean and organize the data
names(religions)[1:2] <- c("County", "Population")

religions <- religions %>%
  distinct()

# Convert data from wide to long format
religions_tidy <- religions %>%
  pivot_longer(
    cols = -c(County, Population),
    names_to = "Religion",
    values_to = "Proportion"
  ) %>%
  drop_na(Proportion)

write_csv(religions_tidy, "Religions_Cleaned.csv")

# 3. Explore average religious proportions
average_religion <- religions_tidy %>%
  group_by(Religion) %>%
  summarise(
    Average = mean(Proportion),
    .groups = "drop"
  )

p1 <- ggplot(average_religion,
             aes(x = reorder(Religion, Average),
                 y = Average)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Average Religious Proportions",
    x = "Religion",
    y = "Average proportion"
  ) +
  theme_minimal()

print(p1)

ggsave("Average_Religion.png", p1,
       width = 9, height = 6)

# Explore religious proportions across counties
p2 <- ggplot(religions,
             aes(x = reorder(County, LDS), y = LDS)) +
  geom_col(fill = "darkgreen") +
  coord_flip() +
  labs(
    title = "LDS Proportion by County",
    x = "County",
    y = "LDS proportion"
  ) +
  theme_minimal()

print(p2)

ggsave("LDS_by_County.png", p2,
       width = 9, height = 8)

# 4. Question 1:
# Does county population correlate with
# the proportion of specific religious groups?

specific_religions <- religions_tidy %>%
  filter(!Religion %in% c("Religious", "Non-Religious"))

p3 <- ggplot(specific_religions,
             aes(x = Population, y = Proportion)) +
  geom_point(color = "steelblue") +
  geom_smooth(method = "lm", se = FALSE,
              color = "red") +
  facet_wrap(~ Religion, scales = "free_y") +
  labs(
    title = "Population and Religious Proportions",
    x = "County population",
    y = "Religious proportion"
  ) +
  theme_minimal()

print(p3)

ggsave("Population_Correlation.png", p3,
       width = 14, height = 10)

# Calculate correlation coefficients
cor_population <- specific_religions %>%
  group_by(Religion) %>%
  summarise(
    Correlation = cor(Population, Proportion,
                      use = "complete.obs"),
    .groups = "drop"
  )

print(cor_population)

# 5. Question 2:
# Does religious affiliation correlate with
# the proportion of non-religious people?

comparison <- specific_religions %>%
  left_join(
    religions %>%
      select(County, `Non-Religious`),
    by = "County"
  )

p4 <- ggplot(comparison,
             aes(x = `Non-Religious`,
                 y = Proportion)) +
  geom_point(color = "purple") +
  geom_smooth(method = "lm", se = FALSE,
              color = "red") +
  facet_wrap(~ Religion, scales = "free_y") +
  labs(
    title = "Religion and Non-Religious Proportions",
    x = "Non-religious proportion",
    y = "Religious proportion"
  ) +
  theme_minimal()

print(p4)

ggsave("Non_Religious_Correlation.png", p4,
       width = 14, height = 10)

cor_nonreligious <- comparison %>%
  group_by(Religion) %>%
  summarise(
    Correlation = cor(`Non-Religious`, Proportion,
                      use = "complete.obs"),
    .groups = "drop"
  )

print(cor_nonreligious)

# 6. Save correlation results
write_csv(cor_population,
          "Population_Correlations.csv")

write_csv(cor_nonreligious,
          "Non_Religious_Correlations.csv")

