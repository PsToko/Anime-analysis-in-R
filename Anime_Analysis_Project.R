# ==========================================================
# Anime Analysis Project (Interactive)
# ==========================================================

library(tidyverse)
library(lubridate)
library(plotly)
library(corrplot)

anime <- read_csv("anime.csv")

# -------------------------
# Dataset overview
# -------------------------
head(anime)
glimpse(anime)
summary(anime)
str(anime)

# -------------------------
# Anime count by type
# -------------------------
p1 <- ggplot(
  anime,
  aes(
    x = type,
    text = paste("Type:", type)
  )
) +
  geom_bar(fill="steelblue") +
  labs(title="Number of Anime by Type",
       x="Type", y="Count") +
  theme_minimal()

ggplotly(p1, tooltip="text")

# -------------------------
# Average score by type
# -------------------------
avg_score <- anime %>%
  group_by(type) %>%
  summarise(AverageScore = mean(score, na.rm=TRUE),
            .groups="drop")

p2 <- ggplot(
  avg_score,
  aes(type, AverageScore,
      text=paste(
        "Type:", type,
        "<br>Average Score:", round(AverageScore,2)
      ))
)+
  geom_col(fill="tomato")+
  labs(title="Average Score by Type",
       x="Type", y="Average Score")+
  theme_minimal()

ggplotly(p2, tooltip="text")

# -------------------------
# Score distribution
# -------------------------
p3 <- ggplot(anime, aes(score))+
  geom_histogram(binwidth=.2,
                 fill="forestgreen",
                 color="white")+
  labs(title="Distribution of Anime Scores",
       x="Score", y="Frequency")+
  theme_minimal()

ggplotly(p3)

# -------------------------
# Top 10 by score
# -------------------------
top_score <- anime %>%
  arrange(desc(score)) %>%
  slice_head(n=10)

p4 <- ggplot(
  top_score,
  aes(reorder(title, score),
      score,
      text=paste(
        "Title:", title,
        "<br>Score:", score
      ))
)+
  geom_col(fill="purple")+
  coord_flip()+
  labs(title="Top 10 Anime by Score",
       x="", y="Score")+
  theme_minimal()

ggplotly(p4, tooltip="text")

# -------------------------
# Top 10 by members
# -------------------------
top_members <- anime %>%
  arrange(desc(members)) %>%
  slice_head(n=10)

p5 <- ggplot(
  top_members,
  aes(reorder(title,members),
      members,
      text=paste(
        "Title:",title,
        "<br>Members:", scales::comma(members)
      ))
)+
  geom_col(fill="darkorange")+
  coord_flip()+
  labs(title="Top 10 Anime by Members",
       x="", y="Members")+
  theme_minimal()

ggplotly(p5, tooltip="text")

# -------------------------
# Episode distribution
# -------------------------
p6 <- ggplot(anime,aes(episodes))+
  geom_histogram(binwidth=5,
                 fill="gold",
                 color="black")+
  labs(title="Distribution of Episodes",
       x="Episodes", y="Count")+
  theme_minimal()

ggplotly(p6)

# -------------------------
# Boxplot
# -------------------------
p7 <- ggplot(
  anime,
  aes(type, score,
      text=paste("Type:",type,
                 "<br>Score:",score))
)+
  geom_boxplot(fill="skyblue")+
  labs(title="Score Distribution by Type",
       x="Type", y="Score")+
  theme_minimal()

ggplotly(p7, tooltip="text")

# -------------------------
# Correlation
# -------------------------
numeric_data <- anime %>%
  select(score, rank, popularity, members, episodes)

corr_matrix <- cor(numeric_data, use="complete.obs")

corrplot(corr_matrix, method="color")

# -------------------------
# Time analysis
# -------------------------
anime <- anime %>%
  mutate(
    year = year(start_date),
    decade = floor(year/10)*10
  )

anime_per_year <- anime %>%
  group_by(year) %>%
  summarise(total=n(), .groups="drop")

p8 <- ggplot(
  anime_per_year,
  aes(year,total,
      text=paste("Year:",year,
                 "<br>Anime:",total))
)+
  geom_line(color="steelblue", linewidth=1)+
  geom_point()+
  labs(title="Anime Released per Year",
       x="Year", y="Anime Released")+
  theme_minimal()

ggplotly(p8, tooltip="text")

score_year <- anime %>%
  group_by(year) %>%
  summarise(avg_score=mean(score,na.rm=TRUE),
            .groups="drop")

p9 <- ggplot(
  score_year,
  aes(year,avg_score,
      text=paste("Year:",year,
                 "<br>Average:",round(avg_score,2)))
)+
  geom_line(color="darkgreen", linewidth=1)+
  geom_point()+
  labs(title="Average Score by Year",
       x="Year", y="Average Score")+
  theme_minimal()

ggplotly(p9, tooltip="text")

members_year <- anime %>%
  group_by(year) %>%
  summarise(avg_members=mean(members,na.rm=TRUE),
            .groups="drop")

p10 <- ggplot(
  members_year,
  aes(year,avg_members,
      text=paste("Year:",year,
                 "<br>Members:",round(avg_members)))
)+
  geom_line(color="red", linewidth=1)+
  geom_point()+
  labs(title="Average Members by Year",
       x="Year", y="Average Members")+
  theme_minimal()

ggplotly(p10, tooltip="text")

# -------------------------
# Decade summary
# -------------------------
anime %>%
  group_by(decade) %>%
  summarise(
    AverageScore=mean(score,na.rm=TRUE),
    AnimeCount=n(),
    .groups="drop"
  )

# -------------------------
# Linear Regression
# -------------------------
model <- lm(score ~ members + popularity + episodes,
            data=anime)

summary(model)
