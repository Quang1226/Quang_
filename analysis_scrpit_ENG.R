# RATIONALE OF ALGORITHM CHOICES (General):
# I use the 'tidyverse' ecosystem because it provides highly readable, efficient,
# and cohesive tools for data manipulation (dplyr, tidyr) and visualization (ggplot2).

# Load necessary library
library(tidyverse)
library(scales) # Used for percentage formatting in Q4 plots

# ==============================================================================
# SETUP: DATA LOADING & MERGING
# ==============================================================================
# Read data
matches_raw <- read_csv("Matches.csv")
stadiums <- read_csv("Stadiums.csv")
teams <- read_csv("Teams.csv")
tournaments <- read_csv("Tournaments.csv")

# Merge datasets to have all necessary columns (Country, TournamentName) in one place
matches_joined <- matches_raw %>%
    left_join(stadiums, by = "StadiumID") %>%
    left_join(tournaments, by = "TournamentID")

# TEST: Check if the join was successful and structure is correct
glimpse(matches_joined)

# ==============================================================================
# QUESTION 1: DATA INSPECTION AND CLEANING
# ==============================================================================
# RATIONALE:
# - `na_if()` is efficient for replacing a specific character ("?") with NA across multiple columns.
# - `mutate` with `as.factor()` and `as.numeric()` ensures variables are of correct types for analysis.
# - A Bar Chart (`geom_bar`) is appropriate for HomePenalty because the number of goals is discrete data.

matches_clean <- matches_joined %>%
    # Replace "?" with NA in all character columns
    mutate(across(where(is.character), ~ na_if(.x, "?"))) %>%
    # Convert specific columns to factors
    mutate(
        Result = as.factor(Result),
        Stage = as.factor(Stage),
        Country = as.factor(Country),
        ExtraTime = as.factor(ExtraTime)
    ) %>%
    # Convert penalties to numeric and replace NAs with 0
    mutate(
        HomePenalty = as.numeric(HomePenalty),
        AwayPenalty = as.numeric(AwayPenalty),
        HomePenalty = replace_na(HomePenalty, 0),
        AwayPenalty = replace_na(AwayPenalty, 0)
    )

# TEST: Check if "?" are removed, classes are correct, and NA in penalties are 0
summary(matches_clean %>% select(Result, Stage, Country, ExtraTime, HomePenalty))

# Visualization for Q1
penalty_matches <- matches_clean %>%
    # Filter matches decided by penalty
    filter(PenaltyShootout == "TRUE" | PenaltyShootout == TRUE)

ggplot(penalty_matches, aes(x = as.factor(HomePenalty))) +
    geom_bar(fill = "steelblue", color = "black") +
    labs(
        title = "Distribution of Home Team Penalty Goals",
        x = "Number of Penalty Goals (Home Team)",
        y = "Frequency"
    ) +
    theme_minimal()

# ==============================================================================
# QUESTION 2: DISTRIBUTION OF HOME TEAM SCORE
# ==============================================================================
# RATIONALE:
# - `facet_wrap` is used to split the histograms cleanly by Stage and Tournament.
# - `case_when` is vectorized and readable for grouping continuous numeric values into categories.

# Histogram 1: By Stage
ggplot(matches_clean, aes(x = HomeTeamScore)) +
    geom_histogram(binwidth = 1, fill = "darkgreen", color = "black") +
    facet_wrap(~Stage, scales = "free_y") +
    labs(title = "Home Team Score Distribution by Stage", x = "Home Team Score", y = "Count") +
    theme_minimal()

# Histogram 2: By Tournament Name
ggplot(matches_clean, aes(x = HomeTeamScore)) +
    geom_histogram(binwidth = 1, fill = "purple", color = "black") +
    facet_wrap(~TournamentName, scales = "free_y") +
    labs(title = "Home Team Score Distribution by Tournament", x = "Home Team Score", y = "Count") +
    theme_minimal()

# Grouping AwayTeamScore
matches_grouped <- matches_clean %>%
    mutate(AwayScoreGroup = case_when(
        AwayTeamScore <= 1 ~ "0-1 goals",
        AwayTeamScore >= 2 & AwayTeamScore <= 3 ~ "2-3 goals",
        AwayTeamScore >= 4 ~ "4 or more goals",
        TRUE ~ "Unknown"
    )) %>%
    # Lock the logical order of factors for plotting
    mutate(AwayScoreGroup = factor(AwayScoreGroup, levels = c("0-1 goals", "2-3 goals", "4 or more goals")))

table(matches_grouped$AwayScoreGroup)

# Histogram 3: By AwayTeamScore Group
ggplot(matches_grouped, aes(x = HomeTeamScore)) +
    geom_histogram(binwidth = 1, fill = "coral", color = "black") +
    facet_wrap(~AwayScoreGroup) +
    labs(title = "Home Team Score Distribution by Away Team Score Group", x = "Home Team Score", y = "Count") +
    theme_minimal()

# ==============================================================================
# QUESTION 3: PENALTY SHOOTOUT ANALYSIS BY TEAM
# ==============================================================================
# RATIONALE:
# - `count()` acts as a shortcut for `group_by` and `summarise(n())`.
# - `left_join` safely retrieves descriptive team details (Name, Code) using IDs.

# Top 5 Home Teams
top_home_penalties <- penalty_matches %>%
    count(HomeTeamID, name = "NumberOfMatches") %>%
    arrange(desc(NumberOfMatches)) %>%
    slice_head(n = 5) %>% # slice_head is safer than head() in tidyverse
    left_join(teams, by = c("HomeTeamID" = "TeamID")) %>%
    select(TeamName, TeamCode, NumberOfMatches)

# Top 5 Away Teams
top_away_penalties <- penalty_matches %>%
    count(AwayTeamID, name = "NumberOfMatches") %>%
    arrange(desc(NumberOfMatches)) %>%
    slice_head(n = 5) %>%
    left_join(teams, by = c("AwayTeamID" = "TeamID")) %>%
    select(TeamName, TeamCode, NumberOfMatches)

# TEST: View the generated tables
print("--- Top 5 Home Teams ---")
print(top_home_penalties)
print("--- Top 5 Away Teams ---")
print(top_away_penalties)

# ==============================================================================
# QUESTION 4: FACTORS INFLUENCING MATCH OUTCOME
# ==============================================================================
# RATIONALE:
# - Selected factors: ExtraTime and Stage.
# - A 100% stacked bar chart (`position = "fill"`) is used because it visualizes the
#   relative proportion of match outcomes (Win/Loss/Draw) regardless of the varying
#   number of total matches in each category.

# Filter out matches where Result is NA for accurate modeling/visualization
analysis_data <- matches_clean %>%
    filter(!is.na(Result))

str(analysis_data %>% select(ExtraTime, Stage, Result))

# Visualizing Factor 1: ExtraTime vs Result
ggplot(analysis_data, aes(x = ExtraTime, fill = Result)) +
    geom_bar(position = "fill") +
    scale_y_continuous(labels = percent_format()) +
    labs(
        title = "Match Outcome Proportion by Extra Time",
        x = "Did the match go to Extra Time?",
        y = "Proportion of Match Outcomes"
    ) +
    theme_minimal()

# Visualizing Factor 2: Stage vs Result
ggplot(analysis_data, aes(x = Stage, fill = Result)) +
    geom_bar(position = "fill") +
    scale_y_continuous(labels = percent_format()) +
    coord_flip() + # Flip x and y axis for better readability of Stage names
    labs(
        title = "Match Outcome Proportion by Competition Stage",
        x = "Competition Stage",
        y = "Proportion of Match Outcomes"
    ) +
    theme_minimal()
