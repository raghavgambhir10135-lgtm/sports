# -------------------------------
# Sports Analytics Project
# -------------------------------

# Step 1: Load libraries
library(ggplot2)
library(dplyr)

# Create output directory for pictures
dir.create("output_pics", showWarnings = FALSE)

# Step 2: Create dataset (sample cricket player stats)
players <- data.frame(
  Name = c("Player A","Player B","Player C","Player D","Player E"),
  Runs = c(500,700,450,800,600),
  Matches = c(20,25,18,30,22),
  Wickets = c(5,10,2,15,8)
)

# Step 3: Calculate batting average (runs per match)
players <- players %>%
  mutate(Batting_Avg = Runs / Matches)

# Step 4: Calculate bowling average (wickets per match)
players <- players %>%
  mutate(Bowling_Avg = Wickets / Matches)

# Step 5: Summary statistics
summary(players)

# Step 6: Bar plot of batting averages
png("output_pics/batting_average.png")
ggplot(players, aes(x=Name, y=Batting_Avg, fill=Name)) +
  geom_bar(stat="identity") +
  labs(title="Batting Average per Player", x="Player", y="Runs per Match") +
  theme_minimal()
dev.off()

# Step 7: Bar plot of wickets taken
png("output_pics/wickets.png")
ggplot(players, aes(x=Name, y=Wickets, fill=Name)) +
  geom_bar(stat="identity") +
  labs(title="Total Wickets per Player", x="Player", y="Wickets") +
  theme_classic()
dev.off()

# Step 8: Scatter plot (Runs vs Matches)
png("output_pics/runs_vs_matches.png")
ggplot(players, aes(x=Matches, y=Runs, color=Name)) +
  geom_point(size=4) +
  geom_smooth(method="lm", se=FALSE, color="black") +
  labs(title="Runs vs Matches", x="Matches Played", y="Total Runs") +
  theme_light()
dev.off()

# Step 9: Ranking players by batting average
players_ranked <- players %>%
  arrange(desc(Batting_Avg))

print(players_ranked)

# Step 10: Correlation analysis
cor(players$Runs, players$Matches)   # Relationship between runs and matches
cor(players$Runs, players$Wickets)   # Relationship between runs and wickets
