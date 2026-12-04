# MLB Draft Prediction Model
# College Baseball Explorer, 2012-2025

library(dplyr)
library(stringr)
library(readr)

# load data
college_batting_raw <- readRDS("data/batting.rds")
college_pitching_raw <- readRDS("data/pitching.rds")
draft_results <- readRDS("data/mlb_draft_results_2012_2026.rds")

# standardize draft school names
draft_results <- draft_results |>
  mutate(
    School = str_squish(`Drafted From`),
    School = case_when(
      School == "Georgia Institute of Technology" ~ "Georgia Tech",
      School == "Texas Tech University" ~ "Texas Tech",
      School == "Louisville" ~ "University of Louisville",
      School == "University of California, Santa Barbara" ~ "University of California-Santa Barbara",
      School == "UNC Wilmington" ~ "University of North Carolina at Wilmington",
      TRUE ~ School
    )
  )

# map draft schools to College Baseball Explorer team names
draft_results <- draft_results |>
  mutate(
    Team = case_when(
      School == "University of Alabama" ~ "Alabama",
      School == "University of Arizona" ~ "Arizona",
      School == "Arizona State University" ~ "Arizona State",
      School == "University of Arkansas" ~ "Arkansas",
      School == "Auburn University" ~ "Auburn",
      School == "Brigham Young University" ~ "BYU",
      School == "Baylor University" ~ "Baylor",
      School == "Boston College" ~ "Boston College",
      School == "University of California" ~ "California",
      School == "University of Central Florida" ~ "Central Florida",
      School == "University of Cincinnati" ~ "Cincinnati",
      School == "Clemson University" ~ "Clemson",
      School == "Duke University" ~ "Duke",
      School == "University of Florida" ~ "Florida",
      School == "Florida State University" ~ "Florida State",
      School == "University of Georgia" ~ "Georgia",
      School == "Georgia Tech" ~ "Georgia Tech",
      School == "University of Houston" ~ "Houston",
      School == "University of Illinois" ~ "Illinois",
      School == "Indiana University" ~ "Indiana",
      School == "University of Iowa" ~ "Iowa",
      School == "University of Kansas" ~ "Kansas",
      School == "Kansas State University" ~ "Kansas State",
      School == "University of Kentucky" ~ "Kentucky",
      School == "Louisiana State University" ~ "LSU",
      School == "University of Louisville" ~ "Louisville",
      School == "University of Maryland" ~ "Maryland",
      School == "University of Miami" ~ "Miami",
      School == "University of Michigan" ~ "Michigan",
      School == "Michigan State University" ~ "Michigan State",
      School == "University of Minnesota" ~ "Minnesota",
      School == "Mississippi State University" ~ "Mississippi State",
      School == "University of Missouri" ~ "Missouri",
      School == "University of Nebraska" ~ "Nebraska",
      School == "University of North Carolina" ~ "North Carolina",
      School == "North Carolina State University" ~ "NC State",
      School == "Northwestern University" ~ "Northwestern",
      School == "University of Notre Dame" ~ "Notre Dame",
      School == "Ohio State University" ~ "Ohio State",
      School == "University of Oklahoma" ~ "Oklahoma",
      School == "Oklahoma State University" ~ "Oklahoma State",
      School == "University of Mississippi" ~ "Ole Miss",
      School == "University of Oregon" ~ "Oregon",
      School == "Pennsylvania State University" ~ "Penn State",
      School == "University of Pittsburgh" ~ "Pittsburgh",
      School == "Purdue University" ~ "Purdue",
      School == "Rutgers University" ~ "Rutgers",
      School == "University of South Carolina" ~ "South Carolina",
      School == "Stanford University" ~ "Stanford",
      School == "Texas Christian University" ~ "TCU",
      School == "University of Tennessee" ~ "Tennessee",
      School == "University of Texas" ~ "Texas",
      School == "Texas A&M University" ~ "Texas A&M",
      School == "Texas Tech" ~ "Texas Tech",
      School == "UCLA" ~ "UCLA",
      School == "University of Southern California" ~ "USC",
      School == "University of Utah" ~ "Utah",
      School == "Vanderbilt University" ~ "Vanderbilt",
      School == "University of Virginia" ~ "Virginia",
      School == "Virginia Tech" ~ "Virginia Tech",
      School == "Wake Forest University" ~ "Wake Forest",
      School == "University of Washington" ~ "Washington",
      School == "West Virginia University" ~ "West Virginia",
      TRUE ~ NA_character_
    )
  )

# clean player names to remove characters indicating handedness
college_batting <- college_batting_raw |>
  mutate(
    Player = Name |>
      str_remove_all("\\*|#|\\?") |>
      str_squish() |>
      str_to_lower()
  )

college_pitching <- college_pitching_raw |>
  mutate(
    Player = Name |>
      str_remove_all("\\*|#|\\?") |>
      str_squish() |>
      str_to_lower()
  )

# there are 249 duplicates in college_pitching
college_pitching <- college_pitching |>
  distinct()

draft_batting <- draft_results |>
  filter(!is.na(Team)) |>
  mutate(
    Player = str_to_lower(str_squish(`Player Name`)),
    College_Season = Year
  )


#### ERROR CHECKING ####

# separates pitchers from batters in draft list
draft_pitching <- draft_batting |>
  filter(POS %in% c("P", "RHP", "LHP")) 

# match drafted players to season's college batting statistics
# draft occurs in July after the season finishes
matched_batters <- draft_batting |>
  inner_join(
    college_batting,
    by = c(
      "Player" = "Player",
      "Team" = "Team",
      "College_Season" = "Season"
    )
  )

matched_pitchers <- draft_pitching |>
  inner_join(
    college_pitching,
    by = c(
      "Player" = "Player",
      "Team" = "Team",
      "College_Season" = "Season"
    )
  )

# number of matched players for each draft year
matched_batters |>
  count(Year, name = "matched_players")

matched_pitchers |>
  count(Year, name = "matched_pitchers")

# total number of matched players
nrow(matched_batters)
nrow(matched_pitchers)

# list of unmatched players
unmatched_batters <- draft_batting |>
  anti_join(
    college_batting,
    by = c(
      "Player" = "Player",
      "Team" = "Team",
      "College_Season" = "Season"
    )
  )

unmatched_batters |>
  select(`Player Name`, Team, Year, `Drafted From`) |>
  head(30)

# players with multiple draft years
# players can be drafted, return to college, and be drafted again
draft_results |>
  filter(!is.na(Team)) |>
  group_by(`Player Name`) |>
  filter(n_distinct(Year) > 1) |>
  arrange(`Player Name`, Year) |>
  select(`Player Name`, Year, Round, Pick, Team)

# shows how many players were drafted once and multiple subsequent times
draft_results |>
  filter(!is.na(Team)) |>
  group_by(`Player Name`) |>
  summarise(
    draft_years = n_distinct(Year),
    first_draft = min(Year),
    last_draft = max(Year),
    .groups = "drop"
  ) |>
  count(draft_years)



#### DATA COMBINATION ####

# combine batters and pitchers preserving all records
college_players <- full_join(
  college_batting,
  college_pitching,
  by = c("Player", "Team", "Season"),
  suffix = c("_bat", "_pit")
)

# create clean draft results to combine with player records
draft_clean <- draft_results |>
  mutate(
    Player = str_to_lower(str_squish(`Player Name`)),
    Year = as.integer(Year),
    Round = as.integer(Round),
    Pick = as.integer(Pick)
  ) |>
  arrange(Year, Round, Pick) |>
  group_by(Year) |>
  mutate(
    Overall_Pick = row_number()
  ) |>
  ungroup() |>
  filter(!is.na(Team)) |>
  select(
    Player,
    Team,
    Year,
    Round,
    Pick,
    Overall_Pick
  )

# standardize player names in player records to all lowercase (matches clean draft results)
college_players <- college_players |>
  mutate(
    Player = str_to_lower(str_squish(Player))
  )

# attach draft results to player records on Player, Team, and Season
# 1 = drafted that year
# 0 = not drafted that year
model_data <- college_players |>
  left_join(
    draft_clean,
    by = c(
      "Player" = "Player",
      "Team" = "Team",
      "Season" = "Year"
    )
  ) |>
  mutate(
    Drafted = if_else(is.na(Overall_Pick), 0L, 1L)
  )

# check for duplicate records
draft_clean |>
  count(Player, Team, Year) |>
  filter(n > 1) |>
  arrange(desc(n))

# for players drafted twice in the same year, preserve best draft position
draft_clean <- draft_clean |>
  group_by(Player, Team, Year) |>
  slice_min(Overall_Pick, n = 1, with_ties = FALSE) |>
  ungroup()

# rejoin player data and draft results
model_data <- college_players |>
  left_join(
    draft_clean,
    by = c(
      "Player" = "Player",
      "Team" = "Team",
      "Season" = "Year"
    )
  ) |>
  mutate(
    Drafted = if_else(is.na(Overall_Pick), 0L, 1L)
  )

# adds a new column for the year the player was first drafted
model_data <- model_data |>
  left_join(
    draft_clean |>
      group_by(Player, Team) |>
      summarise(
        First_Draft_Year = min(Year),
        .groups = "drop"
      ),
    by = c("Player", "Team")
  )

# number of players that returned to college after they were first drafted
model_data |>
  filter(Season > First_Draft_Year) |>
  distinct(Player, Team, Season, First_Draft_Year) |>
  count(First_Draft_Year, name = "players_returning")

# find players who were drafted and then returned to a different school (transferred post draft)
model_data |>
  left_join(
    draft_clean |>
      group_by(Player) |>
      summarise(
        First_Draft_Year = min(Year),
        First_Draft_Team = Team[which.min(Year)],
        .groups = "drop"
      ),
    by = "Player",
    suffix = c("", "_history")
  ) |>
  filter(
    !is.na(First_Draft_Year),
    Season > First_Draft_Year,
    Team != First_Draft_Team
  ) |>
  distinct(Player, Team, Season, First_Draft_Year, First_Draft_Team) |>
  arrange(Player, Season)

# corrects first year draft to be the year before transferring
# example: kyle martin drafted in 2014 from Texas A&M but transfers to South Carolina in 2015 will show first draft year as 2014
model_data <- model_data |>
  select(-First_Draft_Year) |>
  left_join(
    draft_clean |>
      group_by(Player) |>
      summarise(
        First_Draft_Year = min(Year),
        .groups = "drop"
      ),
    by = "Player"
  )

# gives the number of players per season that were already drafted in an earlier year
model_data |>
  filter(Season > First_Draft_Year) |>
  count(Season, name = "previously_drafted_players")

# adds a column to indicate the player has been previously drafted
# 1 = previously drafted
# 0 = not previously drafted
model_data <- model_data |>
  mutate(
    Previously_Drafted = if_else(
      !is.na(First_Draft_Year) & Season > First_Draft_Year,
      1L,
      0L
    )
  )

#### DRAFT ELIGIBILITY DETERMINATION ####

# change '--' in age variable to NA
model_data <- model_data |>
  mutate(
    Age = coalesce(
      na_if(Age_bat, "--"),
      na_if(Age_pit, "--")
    ),
    Age = as.numeric(Age)
  )

# create a team look up table from ncaa_bbStats eligibility_matrix
# look up school names by canonical_name to match college_players df
team_lookup <- eligibility_matrix |>
  distinct(team_id) |>
  mutate(
    Team = vapply(
      team_id,
      function(id) nb$team_registry$team_info(id)$canonical_name,
      character(1)
    )
  )

# create an eligibility lookup table with eligibility_basis from ncaa_bbStats (2021-2026)
# drafted = drafted that season
# class = junior or higher
# tenure = player has appeared in data for at least three seasons
# unknown = class standing and seasons elapsed are missing
# early-or-ineligible = player hasn’t met either class year or tenure threshold
eligibility_lookup <- eligibility_matrix |>
  left_join(team_lookup, by = "team_id") |>
  mutate(
    Player = str_to_lower(str_squish(name)),
    Season = as.integer(year)
  ) |>
  select(
    Player, Team, Season,
    eligibility_basis, class, class_ord, seasons_elapsed
  )

# add eligibility to college_players df
college_players <- college_players |>
  left_join(
    eligibility_lookup,
    by = c("Player", "Team", "Season")
  ) |>
  mutate(
    Eligible = case_when(
      eligibility_basis %in% c("drafted", "class", "tenure") ~ 1L,
      eligibility_basis == "early-or-ineligible" ~ 0L,
      TRUE ~ NA_integer_
    )
  )

# update college_players df to include separate eligibility logic for 2021-2026 and <=2020
# 2021-2026: eligible = drafted, jr/sr class, or 21+
# <= 2020: eligible = 21+
college_players <- college_players |>
  mutate(
    Age = as.numeric(coalesce(
      na_if(Age_bat, "--"),
      na_if(Age_pit, "--")
    )),
    Eligible = case_when(
      # 2021–2026: use class, draft status, or age
      Season >= 2021 & eligibility_basis == "drafted" ~ 1L,
      Season >= 2021 & class %in% c("Jr", "Sr") ~ 1L,
      Season >= 2021 & Age >= 21 ~ 1L,
      Season >= 2021 ~ 0L,
      
      # 2011–2020: age-based approximation
      Season <= 2020 & Age >= 21 ~ 1L,
      Season <= 2020 & Age < 21 ~ 0L,
      
      TRUE ~ NA_integer_
    )
  )

# update the model_data to include the eligible column previously created
model_data <- college_players |>
  left_join(
    draft_clean,
    by = c(
      "Player" = "Player",
      "Team" = "Team",
      "Season" = "Year"
    )
  ) |>
  mutate(
    Drafted = if_else(is.na(Overall_Pick), 0L, 1L)
  )

model_data <- model_data |>
  select(-Eligible) |>
  left_join(
    college_players |>
      select(Player, Team, Season, Eligible),
    by = c("Player", "Team", "Season")
  )

# look at players with missing ages to determine draft status
# all are listed as undrafted
missing_age_players <- model_data |>
  filter(is.na(Age), Drafted == 0) |>
  distinct(Player, Team, Season, .keep_all = TRUE) |>
  arrange(Season, Team, Player) |>
  select(
    Player, Team, Season, Drafted,
    Round, Pick, Overall_Pick
  )

#### MODEL BUILDING ####
# Stage 1: predict whether a player gets drafted using ncaa_bbStats methodology
# Stage 2: for players predicted to be drafted, estimate where they'll be selected using ncaa_bbStats methodology
# Stage 3: predict whether a player gets drafted using advanced sabermetrics
# Stage 4: for players predicted to be drafted, estimate where they'll be selected using advanced sabermetrics

#### STAGE 1 #####

# create training data of batters and pitchers 2012-2025 with traditional statistics
stage1_data <- model_data |>
  filter(Season >= 2012, Season <= 2025) |>
  select(
    Drafted,
    Age,
    Season,
    Conference_bat,
    PA, AB, H_bat, `2B`, `3B`, HR_bat,
    RBI, SB, CS, BB_bat, SO_bat,
    BA, OBP, SLG, OPS,
    W, L, ERA, G_pit, GS, SV,
    IP, H_pit, HR_pit, BB_pit, SO_pit,
    WHIP, H9, HR9, BB9, SO9, `SO/W`
  )

# convert Conference_bat to a factor so it can be used by XGBoost
# all other variables are numeric
# create variable to determine if player is batter or pitcher
stage1_data <- stage1_data |>
  mutate(
    Conference_bat = as.factor(Conference_bat),
    Has_Batting = as.integer(!is.na(PA)),
    Has_Pitching = as.integer(!is.na(IP))
  )

library(xgboost)

# use every variable in stage1_data to predict Drafted without an intercept
# keep rows with NA values - preserves both batters and pitchers
stage1_frame <- model.frame(
  Drafted ~ . - 1,
  data = stage1_data,
  na.action = na.pass
)

# create a numeric matrix using the data from stage1_frame
stage1_x <- model.matrix(
  attr(stage1_frame, "terms"),
  data = stage1_frame
)

# target variable is Drafted
stage1_y <- stage1_data$Drafted

# create folds for rolling-origin validation
validation_years <- 2017:2025

stage1_folds <- lapply(validation_years, function(year) {
  
  list(
    train = which(stage1_data$Season < year), 
    test = which(stage1_data$Season == year) # validation year is the next year after training data years
  )
  
})

names(stage1_folds) <- paste0("validate_", validation_years)

# change infinite values (from divide by 0 in stats) to NA so it can be used by XGBoost
stage1_x[is.infinite(stage1_x)] <- NA

# create train and test data structures for XGBoost
train_2017 <- xgb.DMatrix(
  data = stage1_x[stage1_folds$validate_2017$train, ], # predictor labels from training years
  label = stage1_y[stage1_folds$validate_2017$train] # actual draft outcomes from validation year
)

test_2017 <- xgb.DMatrix(
  data = stage1_x[stage1_folds$validate_2017$test, ],
  label = stage1_y[stage1_folds$validate_2017$test]
)

# Baseline Model

# set parameters
stage1_params <- list(
  objective = "binary:logistic", # predict drafted or not drafted)
  eval_metric = "aucpr", # measures how well the model identifies drafted players. Useful for class imbalance.
  max_depth = 3,  
  eta = 0.1, # limits how much each contributes to overall model
  min_child_weight = 1, # controls how much evidence is needed to create another branch in a tree 
  subsample = 1, # uses 100% of the training rows for each tree
  colsample_bytree = 1 # allows each tree to consider all available predictors
)

# train model
set.seed(123)

stage1_model_2017 <- xgb.train(
  params = stage1_params,
  data = train_2017,
  nrounds = 100, # build 100 trees with each tree attempting to improve on the predictions from the previous trees
  verbose = 1
)

# use trained model to predict the probability of being drafted for every player in the 2017 test set
stage1_pred_2017 <- predict(
  stage1_model_2017,
  newdata = test_2017
)

# compare predictions with actual draft outcomes
stage1_results_2017 <- data.frame(
  Actual = stage1_y[stage1_folds$validate_2017$test],
  Predicted_Probability = stage1_pred_2017
)

stage1_results_2017 |>
  summarise(
    Players = n(),
    Actually_Drafted = sum(Actual == 1),
    Actual_Draft_Rate = mean(Actual == 1),
    Average_Predicted_Probability = mean(Predicted_Probability)
  )

# classify over 50% as drafted
stage1_results_2017 <- stage1_results_2017 |>
  mutate(
    Predicted = as.integer(Predicted_Probability >= 0.50)
  )

# build confusion matrix to compare actual draft vs predicted draft
table(
  Actual = stage1_results_2017$Actual,
  Predicted = stage1_results_2017$Predicted
)

# calculate accuracy metrics for the 50% level
tp <- 96
tn <- 1285
fp <- 88
fn <- 69

precision <- tp / (tp + fp)
recall <- tp / (tp + fn)
specificity <- tn / (tn + fp)
accuracy <- (tp + tn) / (tp + tn + fp + fn)

round(c(
  Precision = precision,
  Recall = recall,
  Specificity = specificity,
  Accuracy = accuracy
), 3)


# evaluate precision and recall at thresholds between 0.10 and 0.90 with 0.10 increments
threshold_results_2017 <- data.frame(
  Threshold = seq(0.10, 0.90, by = 0.10)
) |>
  rowwise() |>
  mutate(
    TP = sum(
      stage1_results_2017$Actual == 1 &
        stage1_results_2017$Predicted_Probability >= Threshold
    ),
    FP = sum(
      stage1_results_2017$Actual == 0 &
        stage1_results_2017$Predicted_Probability >= Threshold
    ),
    FN = sum(
      stage1_results_2017$Actual == 1 &
        stage1_results_2017$Predicted_Probability < Threshold
    ),
    Precision = TP / (TP + FP),
    Recall = TP / (TP + FN)
  ) |>
  ungroup() |>
  mutate(
    across(c(Precision, Recall), ~ round(.x, 3))
  )

threshold_results_2017

# Automate expanding-window validation

stage1_models <- list()
stage1_predictions <- list()

set.seed(123)

for (year in validation_years) {
  
  # Identify training and validation rows
  train_rows <- stage1_folds[[paste0("validate_", year)]]$train
  test_rows <- stage1_folds[[paste0("validate_", year)]]$test
  
  # Create training data
  train_matrix <- xgb.DMatrix(
    data = stage1_x[train_rows, ],
    label = stage1_y[train_rows]
  )
  
  # Create validation data
  test_matrix <- xgb.DMatrix(
    data = stage1_x[test_rows, ]
  )
  
  # Train the model
  model <- xgb.train(
    params = stage1_params,
    data = train_matrix,
    nrounds = 100,
    verbose = 0
  )
  
  # Generate predicted probabilities
  predictions <- predict(model, test_matrix)
  
  # Save the model
  stage1_models[[as.character(year)]] <- model
  
  # Save actual outcomes and predicted probabilities
  stage1_predictions[[as.character(year)]] <- data.frame(
    Season = year,
    Actual = stage1_y[test_rows],
    Predicted_Probability = predictions
  )
}

# Combine predictions from all nine seasons
stage1_all_predictions <- bind_rows(stage1_predictions)

# check average predicted draft rate against actual draft rate
stage1_all_predictions |>
  group_by(Season) |>
  summarise(
    Players = n(),
    Actual_Drafted = sum(Actual == 1),
    Actual_Draft_Rate = mean(Actual == 1),
    Average_Predicted_Probability = mean(Predicted_Probability)
  )

# calculate ROC-AUC and PR-AUC for all sets
stage1_metrics <- stage1_all_predictions |>
  group_by(Season) |>
  group_modify(~ {
    
    roc_result <- roc(
      response = .x$Actual,
      predictor = .x$Predicted_Probability,
      quiet = TRUE
    )
    
    pr_result <- pr.curve(
      scores.class0 = .x$Predicted_Probability[.x$Actual == 1],
      scores.class1 = .x$Predicted_Probability[.x$Actual == 0],
      curve = FALSE
    )
    
    data.frame(
      ROC_AUC = as.numeric(auc(roc_result)),
      PR_AUC = pr_result$auc.integral,
      PR_Baseline = mean(.x$Actual == 1),
      PR_AUC_Lift = pr_result$auc.integral / mean(.x$Actual == 1)
    )
  }) |>
  ungroup() |>
  mutate(
    across(where(is.numeric), ~ round(.x, 3))
  )

stage1_metrics

# calculate precision and recall across all thresholds (0.1-0.9) for all sets
stage1_threshold_metrics <- stage1_all_predictions |>
  group_by(Season) |>
  group_modify(~ {
    
    bind_rows(lapply(seq(0.1, 0.9, by = 0.1), function(threshold) {
      
      predicted <- as.integer(
        .x$Predicted_Probability >= threshold
      )
      
      tp <- sum(predicted == 1 & .x$Actual == 1)
      fp <- sum(predicted == 1 & .x$Actual == 0)
      fn <- sum(predicted == 0 & .x$Actual == 1)
      
      data.frame(
        Threshold = threshold,
        TP = tp,
        FP = fp,
        FN = fn,
        Precision = tp / (tp + fp),
        Recall = tp / (tp + fn),
        Candidates = tp + fp
      )
    }))
  }) |>
  ungroup() |>
  mutate(
    across(c(Precision, Recall), ~ round(.x, 3))
  )

# summarize threshold metrics by threshold
stage1_threshold_summary <- stage1_threshold_metrics |>
  group_by(Threshold) |>
  summarise(
    Seasons_With_Predictions = sum(Candidates > 0),
    Avg_Precision = mean(Precision[Candidates > 0], na.rm = TRUE),
    Avg_Recall = mean(Recall),
    Avg_Candidates = mean(Candidates),
    Avg_TP = mean(TP),
    Avg_FP = mean(FP),
    .groups = "drop"
  ) |>
  mutate(
    across(where(is.numeric), ~ round(.x, 3))
  )

stage1_threshold_summary

# Tune model

# Create all combinations of the four parameters
tuning_grid <- expand.grid(
  max_depth = c(2, 3, 4, 5),
  min_child_weight = c(1, 3, 5),
  subsample = c(0.8, 1.0),
  colsample_bytree = c(0.8, 1.0)
)

# Store results
tuning_results <- vector("list", nrow(tuning_grid))

# test each parameter combination
for (i in seq_len(nrow(tuning_grid))) {
  
  params <- list(
    objective = "binary:logistic",
    eval_metric = "aucpr",
    max_depth = tuning_grid$max_depth[i],
    eta = 0.1,
    min_child_weight = tuning_grid$min_child_weight[i],
    subsample = tuning_grid$subsample[i],
    colsample_bytree = tuning_grid$colsample_bytree[i]
  )
  
  season_results <- numeric(length(validation_years))
  
  for (j in seq_along(validation_years)) {
    
    year <- validation_years[j]
    
    train_rows <- stage1_folds[[paste0("validate_", year)]]$train
    test_rows <- stage1_folds[[paste0("validate_", year)]]$test
    
    train_matrix <- xgb.DMatrix(
      data = stage1_x[train_rows, ],
      label = stage1_y[train_rows]
    )
    
    test_matrix <- xgb.DMatrix(
      data = stage1_x[test_rows, ],
      label = stage1_y[test_rows]
    )
    
    model <- xgb.train(
      params = params,
      data = train_matrix,
      nrounds = 100,
      verbose = 0
    )
    
    predictions <- predict(model, test_matrix)
    
    pr_result <- pr.curve(
      scores.class0 = predictions[stage1_y[test_rows] == 1],
      scores.class1 = predictions[stage1_y[test_rows] == 0],
      curve = FALSE
    )
    
    season_results[j] <- pr_result$auc.integral
  }
  
  tuning_results[[i]] <- data.frame(
    tuning_grid[i, ],
    Average_PR_AUC = mean(season_results),
    SD_PR_AUC = sd(season_results)
  )
}

# Combine and rank results
tuning_results <- bind_rows(tuning_results) |>
  arrange(desc(Average_PR_AUC))

head(tuning_results, 10)

# fine-tine learning rate (eta) and number of trees
# use best max_depth, min_child_weight, subsample, and colsample_bytree from previous tuning
learning_grid <- expand.grid(
  eta = c(0.03, 0.05, 0.10),
  nrounds = c(100, 200, 300, 500, 700)
)

learning_results <- vector("list", nrow(learning_grid))

for (i in seq_len(nrow(learning_grid))) {
  
  params <- list(
    objective = "binary:logistic",
    eval_metric = "aucpr",
    max_depth = 4,
    eta = learning_grid$eta[i],
    min_child_weight = 1,
    subsample = 1,
    colsample_bytree = 0.8
  )
  
  season_results <- numeric(length(validation_years))
  
  for (j in seq_along(validation_years)) {
    
    year <- validation_years[j]
    
    train_rows <- stage1_folds[[paste0("validate_", year)]]$train
    test_rows <- stage1_folds[[paste0("validate_", year)]]$test
    
    train_matrix <- xgb.DMatrix(
      data = stage1_x[train_rows, ],
      label = stage1_y[train_rows]
    )
    
    test_matrix <- xgb.DMatrix(
      data = stage1_x[test_rows, ],
      label = stage1_y[test_rows]
    )
    
    model <- xgb.train(
      params = params,
      data = train_matrix,
      nrounds = learning_grid$nrounds[i],
      verbose = 0
    )
    
    predictions <- predict(model, test_matrix)
    
    pr_result <- PRROC::pr.curve(
      scores.class0 = predictions[stage1_y[test_rows] == 1],
      scores.class1 = predictions[stage1_y[test_rows] == 0],
      curve = FALSE
    )
    
    season_results[j] <- pr_result$auc.integral
  }
  
  learning_results[[i]] <- data.frame(
    learning_grid[i, ],
    Average_PR_AUC = mean(season_results),
    SD_PR_AUC = sd(season_results)
  )
}

learning_results <- bind_rows(learning_results) |>
  arrange(desc(Average_PR_AUC))

learning_results

# use original parameters which yielded best results
# try different scale_pos_weight to weigh positive examples, meaning drafted players have more influence during training
weight_grid <- c(1, 3, 5, 8.7)

weight_results <- vector("list", length(weight_grid))

for (i in seq_along(weight_grid)) {
  
  params <- list(
    objective = "binary:logistic",
    eval_metric = "aucpr",
    max_depth = 3,
    eta = 0.1,
    min_child_weight = 1,
    subsample = 1,
    colsample_bytree = 1,
    scale_pos_weight = weight_grid[i]
  )
  
  season_results <- numeric(length(validation_years))
  
  for (j in seq_along(validation_years)) {
    
    year <- validation_years[j]
    
    train_rows <- stage1_folds[[paste0("validate_", year)]]$train
    test_rows <- stage1_folds[[paste0("validate_", year)]]$test
    
    train_matrix <- xgb.DMatrix(
      data = stage1_x[train_rows, ],
      label = stage1_y[train_rows]
    )
    
    test_matrix <- xgb.DMatrix(
      data = stage1_x[test_rows, ],
      label = stage1_y[test_rows]
    )
    
    model <- xgb.train(
      params = params,
      data = train_matrix,
      nrounds = 100,
      verbose = 0
    )
    
    predictions <- predict(model, test_matrix)
    
    pr_result <- PRROC::pr.curve(
      scores.class0 = predictions[stage1_y[test_rows] == 1],
      scores.class1 = predictions[stage1_y[test_rows] == 0],
      curve = FALSE
    )
    
    season_results[j] <- pr_result$auc.integral
  }
  
  weight_results[[i]] <- data.frame(
    Scale_Pos_Weight = weight_grid[i],
    Average_PR_AUC = mean(season_results),
    SD_PR_AUC = sd(season_results)
  )
}

weight_results <- bind_rows(weight_results) |>
  arrange(desc(Average_PR_AUC))

weight_results

# combine best settings
combined_grid <- data.frame(
  Configuration = c("A", "B", "C", "D"),
  max_depth = c(3, 4, 3, 4),
  min_child_weight = c(1, 1, 1, 1),
  subsample = c(1, 1, 1, 1),
  colsample_bytree = c(1, 0.8, 1, 0.8),
  scale_pos_weight = c(1, 1, 5, 5)
)

combined_results <- vector("list", nrow(combined_grid))

for (i in seq_len(nrow(combined_grid))) {
  
  params <- list(
    objective = "binary:logistic",
    eval_metric = "aucpr",
    max_depth = combined_grid$max_depth[i],
    eta = 0.1,
    min_child_weight = combined_grid$min_child_weight[i],
    subsample = combined_grid$subsample[i],
    colsample_bytree = combined_grid$colsample_bytree[i],
    scale_pos_weight = combined_grid$scale_pos_weight[i]
  )
  
  season_results <- numeric(length(validation_years))
  
  for (j in seq_along(validation_years)) {
    
    year <- validation_years[j]
    
    train_rows <- stage1_folds[[paste0("validate_", year)]]$train
    test_rows <- stage1_folds[[paste0("validate_", year)]]$test
    
    train_matrix <- xgb.DMatrix(
      data = stage1_x[train_rows, ],
      label = stage1_y[train_rows]
    )
    
    test_matrix <- xgb.DMatrix(
      data = stage1_x[test_rows, ],
      label = stage1_y[test_rows]
    )
    
    model <- xgb.train(
      params = params,
      data = train_matrix,
      nrounds = 100,
      verbose = 0
    )
    
    predictions <- predict(model, test_matrix)
    
    pr_result <- PRROC::pr.curve(
      scores.class0 = predictions[stage1_y[test_rows] == 1],
      scores.class1 = predictions[stage1_y[test_rows] == 0],
      curve = FALSE
    )
    
    season_results[j] <- pr_result$auc.integral
  }
  
  combined_results[[i]] <- data.frame(
    Configuration = combined_grid$Configuration[i],
    Average_PR_AUC = mean(season_results),
    SD_PR_AUC = sd(season_results)
  )
}

combined_results <- bind_rows(combined_results) |>
  arrange(desc(Average_PR_AUC))

combined_results

# compare original: max_depth = 3, eta = 0.1, min_child_weight = 1, subsample = 1, colsample_bytree = 1, scale_pos_weight = 1 to
# max_depth = 3, eta = 0.1, min_child_weight = 1, subsample = 1, colsample_bytree = 1, scale_pos_weight = 5
# season by season to see how each model performs
stage1_best_params <- list(
  objective = "binary:logistic",
  eval_metric = "aucpr",
  max_depth = 3,
  eta = 0.1,
  min_child_weight = 1,
  subsample = 1,
  colsample_bytree = 1,
  scale_pos_weight = 5
)

season_comparison <- data.frame(
  Season = validation_years,
  Baseline_PR_AUC = NA_real_,
  Weighted_PR_AUC = NA_real_
)

for (j in seq_along(validation_years)) {
  
  year <- validation_years[j]
  
  train_rows <- stage1_folds[[paste0("validate_", year)]]$train
  test_rows <- stage1_folds[[paste0("validate_", year)]]$test
  
  train_matrix <- xgb.DMatrix(
    data = stage1_x[train_rows, ],
    label = stage1_y[train_rows]
  )
  
  test_matrix <- xgb.DMatrix(
    data = stage1_x[test_rows, ]
  )
  
  # Original baseline
  baseline_model <- xgb.train(
    params = stage1_params,
    data = train_matrix,
    nrounds = 100,
    verbose = 0
  )
  
  baseline_predictions <- predict(
    baseline_model,
    test_matrix
  )
  
  # Weighted model
  weighted_model <- xgb.train(
    params = stage1_best_params,
    data = train_matrix,
    nrounds = 100,
    verbose = 0
  )
  
  weighted_predictions <- predict(
    weighted_model,
    test_matrix
  )
  
  actual <- stage1_y[test_rows]
  
  baseline_pr <- PRROC::pr.curve(
    scores.class0 = baseline_predictions[actual == 1],
    scores.class1 = baseline_predictions[actual == 0],
    curve = FALSE
  )
  
  weighted_pr <- PRROC::pr.curve(
    scores.class0 = weighted_predictions[actual == 1],
    scores.class1 = weighted_predictions[actual == 0],
    curve = FALSE
  )
  
  season_comparison$Baseline_PR_AUC[j] <- baseline_pr$auc.integral
  season_comparison$Weighted_PR_AUC[j] <- weighted_pr$auc.integral
}

season_comparison <- season_comparison |>
  mutate(
    Difference = Weighted_PR_AUC - Baseline_PR_AUC
  ) |>
  mutate(across(where(is.numeric), ~ round(.x, 4)))

season_comparison

# train model when weight=5 and save predictions
stage1_weighted_predictions <- list()

set.seed(123)

for (year in validation_years) {
  
  train_rows <- stage1_folds[[paste0("validate_", year)]]$train
  test_rows <- stage1_folds[[paste0("validate_", year)]]$test
  
  train_matrix <- xgb.DMatrix(
    data = stage1_x[train_rows, ],
    label = stage1_y[train_rows]
  )
  
  test_matrix <- xgb.DMatrix(
    data = stage1_x[test_rows, ]
  )
  
  model <- xgb.train(
    params = stage1_best_params,
    data = train_matrix,
    nrounds = 100,
    verbose = 0
  )
  
  predictions <- predict(model, test_matrix)
  
  stage1_weighted_predictions[[as.character(year)]] <-
    data.frame(
      Season = year,
      Actual = stage1_y[test_rows],
      Predicted_Probability = predictions
    )
}

stage1_weighted_all_predictions <- bind_rows(
  stage1_weighted_predictions
)

# use predictions from both models (baseline weight =1 and weight=5) across three threshold levels
# calculate precision and recall
calculate_threshold_metrics <- function(data, model_name) {
  
  bind_rows(lapply(sort(unique(data$Season)), function(year) {
    
    season_data <- data |>
      filter(Season == year)
    
    bind_rows(lapply(c(0.30, 0.40, 0.50), function(threshold) {
      
      predicted <- as.integer(
        season_data$Predicted_Probability >= threshold
      )
      
      TP <- sum(predicted == 1 & season_data$Actual == 1)
      FP <- sum(predicted == 1 & season_data$Actual == 0)
      FN <- sum(predicted == 0 & season_data$Actual == 1)
      
      tibble(
        Season = year,
        Threshold = threshold,
        TP = TP,
        FP = FP,
        FN = FN,
        Precision = ifelse(TP + FP > 0, TP / (TP + FP), NA_real_),
        Recall = TP / (TP + FN),
        Candidates = sum(predicted == 1)
      )
    }))
  })) |>
    mutate(Model = model_name)
}

baseline_threshold_results <- calculate_threshold_metrics(
  stage1_all_predictions,
  "Baseline"
)

weighted_threshold_results <- calculate_threshold_metrics(
  stage1_weighted_all_predictions,
  "Weighted"
)

threshold_comparison <- bind_rows(
  baseline_threshold_results,
  weighted_threshold_results
)

# compare averages for baseline and weight=5 model
threshold_comparison |>
  group_by(Model, Threshold) |>
  summarise(
    Avg_Precision = mean(Precision, na.rm = TRUE),
    Avg_Recall = mean(Recall, na.rm = TRUE),
    Avg_Candidates = mean(Candidates),
    Avg_TP = mean(TP),
    Avg_FP = mean(FP),
    .groups = "drop"
  )

#### STAGE 2 #####
stage2_data <- model_data |>
  filter(
    Season >= 2012,
    Season <= 2025,
    Drafted == 1
  ) |>
  select(
    Overall_Pick,
    Age,
    Season,
    Conference_bat,
    PA, AB, H_bat, `2B`, `3B`, HR_bat,
    RBI, SB, CS, BB_bat, SO_bat,
    BA, OBP, SLG, OPS,
    W, L, ERA, G_pit, GS, SV,
    IP, H_pit, HR_pit, BB_pit, SO_pit,
    WHIP, H9, HR9, BB9, SO9, `SO/W`
  ) |>
  mutate(
    Has_Batting = as.integer(!is.na(PA)),
    Has_Pitching = as.integer(!is.na(IP))
  )

# create model frame, predictor variables, and outcome variable
stage2_frame <- model.frame(
  Overall_Pick ~ . - 1, # predict overall pick
  data = stage2_data,
  na.action = na.pass
)

stage2_x <- model.matrix( # predictor variables
  attr(stage2_frame, "terms"),
  data = stage2_frame
)

stage2_y <- stage2_frame$Overall_Pick # actual draft positions

# change any infinite values (from divide by 0) to NA
stage2_x[is.infinite(stage2_x)] <- NA

# create validation folds
validation_years <- 2017:2025

stage2_folds <- lapply(validation_years, function(year) {
  list(
    train = which(stage2_data$Season < year),
    test = which(stage2_data$Season == year)
  )
})

names(stage2_folds) <- paste0("validate_", validation_years)

# build training and testing data
train_2017_stage2 <- xgb.DMatrix(
  data = stage2_x[stage2_folds$validate_2017$train, ],
  label = stage2_y[stage2_folds$validate_2017$train]
)

test_2017_stage2 <- xgb.DMatrix(
  data = stage2_x[stage2_folds$validate_2017$test, ],
  label = stage2_y[stage2_folds$validate_2017$test]
)

# define parameters
# regression model minimizes squared error
stage2_params <- list(
  objective = "reg:squarederror",
  eval_metric = "rmse",
  max_depth = 3,
  eta = 0.1,
  min_child_weight = 1,
  subsample = 1,
  colsample_bytree = 1
)

# train model
set.seed(123)

stage2_model_2017 <- xgb.train(
  params = stage2_params,
  data = train_2017_stage2,
  nrounds = 100,
  verbose = 1
)

# generate predictions with test data
stage2_predictions_2017 <- predict(
  stage2_model_2017,
  test_2017_stage2
)

# calculate how far off predictions are from actual draft place using mae and rmse
stage2_actual_2017 <- stage2_y[stage2_folds$validate_2017$test]

stage2_mae_2017 <- mean(
  abs(stage2_predictions_2017 - stage2_actual_2017)
)

stage2_rmse_2017 <- sqrt(
  mean((stage2_predictions_2017 - stage2_actual_2017)^2)
)

stage2_mae_2017
stage2_rmse_2017

# find median draft pick for 2012-2016 data
# compare this to model mae and rmse
baseline_prediction_2017 <- median(
  stage2_y[stage2_folds$validate_2017$train]
)

baseline_mae_2017 <- mean(
  abs(baseline_prediction_2017 - stage2_actual_2017)
)

baseline_rmse_2017 <- sqrt(
  mean((baseline_prediction_2017 - stage2_actual_2017)^2)
)

baseline_prediction_2017
baseline_mae_2017
baseline_rmse_2017

# run all 9 validation folds
stage2_results <- lapply(names(stage2_folds), function(fold_name) {
  
  fold <- stage2_folds[[fold_name]]
  
  # training and testing data
  train_matrix <- xgb.DMatrix(
    data = stage2_x[fold$train, ],
    label = stage2_y[fold$train]
  )
  
  test_matrix <- xgb.DMatrix(
    data = stage2_x[fold$test, ],
    label = stage2_y[fold$test]
  )
  
  # train XGBoost model
  set.seed(123)
  
  model <- xgb.train(
    params = stage2_params,
    data = train_matrix,
    nrounds = 100,
    verbose = 0
  )
  
  # generate predictions
  predictions <- predict(model, test_matrix)
  actual <- stage2_y[fold$test]
  
  # median baseline, using training data only
  baseline_prediction <- median(stage2_y[fold$train])
  
  # calculate metrics
  data.frame(
    Season = as.integer(sub("validate_", "", fold_name)),
    Players = length(actual),
    XGBoost_MAE = mean(abs(predictions - actual)),
    XGBoost_RMSE = sqrt(mean((predictions - actual)^2)),
    Baseline_MAE = mean(abs(baseline_prediction - actual)),
    Baseline_RMSE = sqrt(mean((baseline_prediction - actual)^2))
  )
})

stage2_results <- bind_rows(stage2_results)

stage2_results

# save individual predictions
# each row is a drafted player
# variables for actual_pick, predicted_pick, difference between actual and predicted, and absolute error
stage2_prediction_details <- lapply(names(stage2_folds), function(fold_name) {
  
  fold <- stage2_folds[[fold_name]]
  
  train_matrix <- xgb.DMatrix(
    data = stage2_x[fold$train, ],
    label = stage2_y[fold$train]
  )
  
  test_matrix <- xgb.DMatrix(
    data = stage2_x[fold$test, ],
    label = stage2_y[fold$test]
  )
  
  set.seed(123)
  
  model <- xgb.train(
    params = stage2_params,
    data = train_matrix,
    nrounds = 100,
    verbose = 0
  )
  
  predictions <- predict(model, test_matrix)
  actual <- stage2_y[fold$test]
  
  data.frame(
    Season = as.integer(sub("validate_", "", fold_name)),
    Actual_Pick = actual,
    Predicted_Pick = predictions,
    Error = predictions - actual,
    Absolute_Error = abs(predictions - actual)
  )
})

stage2_prediction_details <- bind_rows(stage2_prediction_details)

# summarize errors
stage2_prediction_details |>
  summarise(
    Mean_Error = mean(Error),
    Median_Error = median(Error),
    Mean_Absolute_Error = mean(Absolute_Error),
    RMSE = sqrt(mean(Error^2)),
    Correlation = cor(Actual_Pick, Predicted_Pick)
  )

# break down errors by draft round
# this is not actually draft round. It divides all draftees from all years and divides by 30
stage2_prediction_details |>
  mutate(
    Actual_Round = ceiling(Actual_Pick / 30) # estimates 30 picks per round
  ) |>
  group_by(Actual_Round) |>
  summarise(
    Players = n(),
    MAE = mean(Absolute_Error),
    RMSE = sqrt(mean(Error^2)),
    Mean_Error = mean(Error),
    .groups = "drop"
  )

# break down errors by draft section (early, middle, late) and year
# Get total number of selections in each draft year
draft_year_lengths <- draft_results |>
  mutate(Year = as.integer(Year)) |>
  count(Year, name = "Total_Picks")

# Combine original and tuned predictions
stage2_portion_details <- stage2_prediction_details |>
  select(Season, Actual_Pick, Original_Predicted = Predicted_Pick) |>
  inner_join(
    stage2_tuned_all_predictions |>
      select(Season, Actual_Pick, Tuned_Predicted = Predicted_Pick),
    by = c("Season", "Actual_Pick")
  ) |>
  left_join(
    draft_year_lengths,
    by = c("Season" = "Year")
  ) |>
  mutate(
    Draft_Percentile = Actual_Pick / Total_Picks,
    Draft_Portion = case_when(
      Draft_Percentile <= 1/3 ~ "Early",
      Draft_Percentile <= 2/3 ~ "Middle",
      TRUE ~ "Late"
    )
  )

# Compare prediction accuracy across draft portions
stage2_portion_results <- stage2_portion_details |>
  group_by(Draft_Portion) |>
  summarise(
    Players = n(),
    
    Original_MAE = mean(abs(Actual_Pick - Original_Predicted)),
    Original_RMSE = sqrt(mean((Actual_Pick - Original_Predicted)^2)),
    
    Tuned_MAE = mean(abs(Actual_Pick - Tuned_Predicted)),
    Tuned_RMSE = sqrt(mean((Actual_Pick - Tuned_Predicted)^2)),
    
    Original_Mean_Error = mean(Original_Predicted - Actual_Pick),
    Tuned_Mean_Error = mean(Tuned_Predicted - Actual_Pick),
    
    .groups = "drop"
  ) |>
  mutate(
    Draft_Portion = factor(
      Draft_Portion,
      levels = c("Early", "Middle", "Late")
    )
  ) |>
  arrange(Draft_Portion)

stage2_portion_results

# try using a log-transformed regression
# treats early pick differences (positions 10-30) as more substantial than later differences (positions 250-270)
stage2_log_y <- log(stage2_y)

summary(stage2_log_y)

stage2_log_results <- lapply(names(stage2_folds), function(fold_name) {
  
  fold <- stage2_folds[[fold_name]]
  
  train_matrix <- xgb.DMatrix(
    data = stage2_x[fold$train, ],
    label = stage2_log_y[fold$train]
  )
  
  test_matrix <- xgb.DMatrix(
    data = stage2_x[fold$test, ],
    label = stage2_log_y[fold$test]
  )
  
  set.seed(123)
  
  model <- xgb.train(
    params = stage2_params,
    data = train_matrix,
    nrounds = 100,
    verbose = 0
  )
  
  # Predictions are initially on the log scale
  log_predictions <- predict(model, test_matrix)
  
  # Convert predictions back to overall draft picks
  predictions <- exp(log_predictions)
  
  actual <- stage2_y[fold$test]
  
  # Original-scale median benchmark
  baseline_prediction <- median(stage2_y[fold$train])
  
  data.frame(
    Season = as.integer(sub("validate_", "", fold_name)),
    Players = length(actual),
    MAE = mean(abs(predictions - actual)),
    RMSE = sqrt(mean((predictions - actual)^2)),
    Baseline_MAE = mean(abs(baseline_prediction - actual)),
    Baseline_RMSE = sqrt(mean((baseline_prediction - actual)^2))
  )
})

stage2_log_results <- bind_rows(stage2_log_results)

stage2_log_results

# compare mae and rmse for square regression to log regression
data.frame(
  Model = c("Original Regression", "Log Regression"),
  MAE = c(
    mean(stage2_prediction_details$Absolute_Error),
    weighted.mean(stage2_log_results$MAE, stage2_log_results$Players)
  ),
  RMSE = c(
    sqrt(mean(stage2_prediction_details$Error^2)),
    sqrt(weighted.mean(stage2_log_results$RMSE^2, stage2_log_results$Players))
  )
)

# try absolute-error regression
stage2_mae_params <- list(
  objective = "reg:absoluteerror",
  eval_metric = "mae",
  max_depth = 3,
  eta = 0.1,
  min_child_weight = 1,
  subsample = 1,
  colsample_bytree = 1
)

# run for all 9 validation folds
stage2_mae_results <- lapply(names(stage2_folds), function(fold_name) {
  
  fold <- stage2_folds[[fold_name]]
  
  train_matrix <- xgb.DMatrix(
    data = stage2_x[fold$train, ],
    label = stage2_y[fold$train]
  )
  
  test_matrix <- xgb.DMatrix(
    data = stage2_x[fold$test, ],
    label = stage2_y[fold$test]
  )
  
  set.seed(123)
  
  model <- xgb.train(
    params = stage2_mae_params,
    data = train_matrix,
    nrounds = 100,
    verbose = 0
  )
  
  predictions <- predict(model, test_matrix)
  actual <- stage2_y[fold$test]
  
  baseline_prediction <- median(stage2_y[fold$train])
  
  data.frame(
    Season = as.integer(sub("validate_", "", fold_name)),
    Players = length(actual),
    MAE = mean(abs(predictions - actual)),
    RMSE = sqrt(mean((predictions - actual)^2)),
    Baseline_MAE = mean(abs(baseline_prediction - actual)),
    Baseline_RMSE = sqrt(mean((baseline_prediction - actual)^2))
  )
})

stage2_mae_results <- bind_rows(stage2_mae_results)

stage2_mae_results

# compare square, log, and absolute-error regressions
data.frame(
  Model = c(
    "Original Regression",
    "Log Regression",
    "Absolute-Error Regression"
  ),
  MAE = c(
    mean(stage2_prediction_details$Absolute_Error),
    weighted.mean(stage2_log_results$MAE, stage2_log_results$Players),
    weighted.mean(stage2_mae_results$MAE, stage2_mae_results$Players)
  ),
  RMSE = c(
    sqrt(mean(stage2_prediction_details$Error^2)),
    sqrt(weighted.mean(stage2_log_results$RMSE^2, stage2_log_results$Players)),
    sqrt(weighted.mean(stage2_mae_results$RMSE^2, stage2_mae_results$Players))
  )
)

# fine tune ordinary square-error regression
# start with tree depth and child weight combinations
depth_grid <- expand.grid(
  max_depth = c(2, 3, 4, 5),
  min_child_weight = c(1, 3, 5)
)

# train and evaluate models
# keep eta = 0.1, subsample = 1, colsample_bytree = 1, and nrounds = 100
depth_results <- list()

for (i in 1:nrow(depth_grid)) {
  
  current_params <- list(
    objective = "reg:squarederror",
    eval_metric = "rmse",
    max_depth = depth_grid$max_depth[i],
    eta = 0.1,
    min_child_weight = depth_grid$min_child_weight[i],
    subsample = 1,
    colsample_bytree = 1
  )
  
  fold_predictions <- list()
  
  for (fold_name in names(stage2_folds)) {
    
    fold <- stage2_folds[[fold_name]]
    
    dtrain <- xgb.DMatrix(
      data = stage2_x[fold$train, ],
      label = stage2_y[fold$train],
      missing = NA
    )
    
    dtest <- xgb.DMatrix(
      data = stage2_x[fold$test, ],
      label = stage2_y[fold$test],
      missing = NA
    )
    
    model <- xgb.train(
      params = current_params,
      data = dtrain,
      nrounds = 100,
      verbose = 0
    )
    
    predictions <- predict(model, dtest)
    
    fold_predictions[[fold_name]] <- data.frame(
      Actual = stage2_y[fold$test],
      Predicted = predictions
    )
  }
  
  all_predictions <- do.call(rbind, fold_predictions)
  
  depth_results[[i]] <- data.frame(
    max_depth = depth_grid$max_depth[i],
    min_child_weight = depth_grid$min_child_weight[i],
    MAE = mean(abs(all_predictions$Predicted - all_predictions$Actual)),
    RMSE = sqrt(mean((all_predictions$Predicted - all_predictions$Actual)^2))
  )
}

depth_results_table <- do.call(rbind, depth_results)

depth_results_table <- depth_results_table |>
  arrange(MAE)

depth_results_table

# combination of eta and nrounds
learning_grid <- expand.grid(
  eta = c(0.03, 0.05, 0.1),
  nrounds = c(100, 200, 300, 500, 700)
)

# keep best max_depth and min_child_weight
# loop through eta and nrounds combos
learning_results <- list()

for (i in 1:nrow(learning_grid)) {
  
  current_params <- list(
    objective = "reg:squarederror",
    eval_metric = "rmse",
    max_depth = 3,
    eta = learning_grid$eta[i],
    min_child_weight = 5,
    subsample = 1,
    colsample_bytree = 1,
    seed = 123
  )
  
  fold_predictions <- list()
  
  for (fold_name in names(stage2_folds)) {
    
    fold <- stage2_folds[[fold_name]]
    
    dtrain <- xgb.DMatrix(
      data = stage2_x[fold$train, ],
      label = stage2_y[fold$train],
      missing = NA
    )
    
    dtest <- xgb.DMatrix(
      data = stage2_x[fold$test, ],
      label = stage2_y[fold$test],
      missing = NA
    )
    
    model <- xgb.train(
      params = current_params,
      data = dtrain,
      nrounds = learning_grid$nrounds[i],
      verbose = 0
    )
    
    predictions <- predict(model, dtest)
    
    fold_predictions[[fold_name]] <- data.frame(
      Actual = stage2_y[fold$test],
      Predicted = predictions
    )
  }
  
  all_predictions <- do.call(rbind, fold_predictions)
  
  learning_results[[i]] <- data.frame(
    eta = learning_grid$eta[i],
    nrounds = learning_grid$nrounds[i],
    MAE = mean(abs(all_predictions$Predicted - all_predictions$Actual)),
    RMSE = sqrt(mean((all_predictions$Predicted - all_predictions$Actual)^2))
  )
}

learning_results_table <- do.call(rbind, learning_results) |>
  arrange(MAE)

learning_results_table

# subsample and colsample_bytree combinations
sampling_grid <- expand.grid(
  subsample = c(0.7, 0.8, 0.9, 1.0),
  colsample_bytree = c(0.7, 0.8, 0.9, 1.0)
)

# keep best max_depth, eta, min_child_weight
sampling_results <- list()

for (i in 1:nrow(sampling_grid)) {
  
  current_params <- list(
    objective = "reg:squarederror",
    eval_metric = "rmse",
    max_depth = 3,
    eta = 0.10,
    min_child_weight = 5,
    seed = 123,
    subsample = sampling_grid$subsample[i],
    colsample_bytree = sampling_grid$colsample_bytree[i]
  )
  
  fold_predictions <- list()
  
  for (fold_name in names(stage2_folds)) {
    
    fold <- stage2_folds[[fold_name]]
    
    dtrain <- xgb.DMatrix(
      data = stage2_x[fold$train, ],
      label = stage2_y[fold$train],
      missing = NA
    )
    
    dtest <- xgb.DMatrix(
      data = stage2_x[fold$test, ],
      label = stage2_y[fold$test],
      missing = NA
    )
    
    model <- xgb.train(
      params = current_params,
      data = dtrain,
      nrounds = 100, # best nrounds
      verbose = 0
    )
    
    predictions <- predict(model, dtest)
    
    fold_predictions[[fold_name]] <- data.frame(
      Actual = stage2_y[fold$test],
      Predicted = predictions
    )
  }
  
  all_predictions <- do.call(rbind, fold_predictions)
  
  sampling_results[[i]] <- data.frame(
    subsample = sampling_grid$subsample[i],
    colsample_bytree = sampling_grid$colsample_bytree[i],
    MAE = mean(abs(all_predictions$Predicted - all_predictions$Actual)),
    RMSE = sqrt(mean((all_predictions$Predicted - all_predictions$Actual)^2))
  )
}

sampling_results_table <- do.call(rbind, sampling_results) |>
  arrange(MAE)

sampling_results_table

# combination of best settings
stage2_tuned_params <- list(
  objective = "reg:squarederror",
  eval_metric = "rmse",
  max_depth = 3,
  eta = 0.10,
  min_child_weight = 5,
  subsample = 0.7,
  colsample_bytree = 0.8,
  seed = 123
)

stage2_tuned_nrounds <- 100

# predict over all 9 validation seasons
stage2_tuned_predictions <- list()

for (fold_name in names(stage2_folds)) {
  
  fold <- stage2_folds[[fold_name]]
  
  dtrain <- xgb.DMatrix(
    data = stage2_x[fold$train, ],
    label = stage2_y[fold$train],
    missing = NA
  )
  
  dtest <- xgb.DMatrix(
    data = stage2_x[fold$test, ],
    label = stage2_y[fold$test],
    missing = NA
  )
  
  model <- xgb.train(
    params = stage2_tuned_params,
    data = dtrain,
    nrounds = stage2_tuned_nrounds,
    verbose = 0
  )
  
  predictions <- predict(model, dtest)
  
  stage2_tuned_predictions[[fold_name]] <- data.frame(
    Season = stage2_data$Season[fold$test],
    Actual_Pick = stage2_y[fold$test],
    Predicted_Pick = predictions
  )
}

stage2_tuned_all_predictions <- do.call(
  rbind,
  stage2_tuned_predictions
)

# summarize errors
stage2_tuned_all_predictions |>
  summarise(
    Players = n(),
    Tuned_MAE = mean(abs(Predicted_Pick - Actual_Pick)),
    Tuned_RMSE = sqrt(mean((Predicted_Pick - Actual_Pick)^2))
  )

# calculate season-by-season errors
stage2_tuned_comparison <- stage2_tuned_all_predictions |>
  group_by(Season) |>
  summarise(
    Players = n(),
    Tuned_MAE = mean(abs(Predicted_Pick - Actual_Pick)),
    Tuned_RMSE = sqrt(mean((Predicted_Pick - Actual_Pick)^2)),
    .groups = "drop"
  ) |>
  left_join(
    stage2_prediction_details |>
      group_by(Season) |>
      summarise(
        Original_MAE = mean(Absolute_Error),
        Original_RMSE = sqrt(mean(Error^2)),
        .groups = "drop"
      ),
    by = "Season"
  ) |>
  mutate(
    MAE_Improvement = Original_MAE - Tuned_MAE,
    RMSE_Improvement = Original_RMSE - Tuned_RMSE
  )

stage2_tuned_comparison

# test out several random seeds to check if MAE and RMSE improvement is consistent
stage2_seeds <- 1:10

seed_results <- list()

for (s in stage2_seeds) {
  
  current_params <- stage2_tuned_params
  current_params$seed <- s
  
  fold_predictions <- list()
  
  for (fold_name in names(stage2_folds)) {
    
    fold <- stage2_folds[[fold_name]]
    
    dtrain <- xgb.DMatrix(
      data = stage2_x[fold$train, ],
      label = stage2_y[fold$train],
      missing = NA
    )
    
    dtest <- xgb.DMatrix(
      data = stage2_x[fold$test, ],
      label = stage2_y[fold$test],
      missing = NA
    )
    
    model <- xgb.train(
      params = current_params,
      data = dtrain,
      nrounds = stage2_tuned_nrounds,
      verbose = 0
    )
    
    predictions <- predict(model, dtest)
    
    fold_predictions[[fold_name]] <- data.frame(
      Actual = stage2_y[fold$test],
      Predicted = predictions
    )
  }
  
  all_predictions <- do.call(rbind, fold_predictions)
  
  seed_results[[as.character(s)]] <- data.frame(
    Seed = s,
    MAE = mean(abs(all_predictions$Predicted - all_predictions$Actual)),
    RMSE = sqrt(mean((all_predictions$Predicted - all_predictions$Actual)^2))
  )
}

seed_results_table <- do.call(rbind, seed_results)

seed_results_table

# check to see whether fine-tuning of model improved predictions across draft or only late-pick players
stage2_error_comparison <- stage2_tuned_all_predictions |>
  mutate(
    Original_Predicted = stage2_prediction_details$Predicted_Pick,
    Original_Error = Original_Predicted - Actual_Pick,
    Tuned_Error = Predicted_Pick - Actual_Pick,
    Original_Absolute_Error = abs(Original_Error),
    Tuned_Absolute_Error = abs(Tuned_Error),
    Actual_Round = ceiling(Actual_Pick / 30)
  )

# check errors by round and compare to original model
stage2_round_comparison <- stage2_error_comparison |>
  group_by(Actual_Round) |>
  summarise(
    Players = n(),
    Original_MAE = mean(Original_Absolute_Error),
    Tuned_MAE = mean(Tuned_Absolute_Error),
    Original_RMSE = sqrt(mean(Original_Error^2)),
    Tuned_RMSE = sqrt(mean(Tuned_Error^2)),
    MAE_Improvement = Original_MAE - Tuned_MAE,
    RMSE_Improvement = Original_RMSE - Tuned_RMSE,
    .groups = "drop"
  )

stage2_round_comparison

#### STAGES 1 and 2 TESTING ####
# stages 1 and 2 models with fine tuned parameters
# trained on 2012-2025 data
stage1_final_model <- xgb.train(
  params = stage1_best_params,
  data = xgb.DMatrix(
    data = stage1_x,
    label = stage1_y
  ),
  nrounds = 100,
  verbose = 0
)

stage2_final_model <- xgb.train(
  params = stage2_tuned_params,
  data = xgb.DMatrix(
    data = stage2_x,
    label = stage2_y
  ),
  nrounds = stage2_tuned_nrounds,
  verbose = 0
)

# prepare data for prediction matrix
stage1_2026 <- model_data |>
  filter(Season == 2026) |>
  mutate(
    Has_Batting = as.integer(!is.na(Name_bat)),
    Has_Pitching = as.integer(!is.na(Name_pit)),
    Conference_bat = factor(
      Conference_bat,
      levels = levels(stage1_data$Conference_bat)
    )
  ) |>
  select(all_of(names(stage1_data)))

# create predictor matrix
stage1_2026_frame <- model.frame(
  attr(stage1_frame, "terms"),
  data = stage1_2026,
  na.action = na.pass
)

stage1_2026_x <- model.matrix(
  attr(stage1_frame, "terms"),
  data = stage1_2026_frame
)

stage1_2026_x[is.infinite(stage1_2026_x)] <- NA

# predict draft probabilities for 2026 holdout season
stage1_2026_predictions <- predict(
  stage1_final_model,
  newdata = xgb.DMatrix(data = stage1_2026_x)
)

stage1_2026 <- stage1_2026 |>
  mutate(
    Predicted_Probability = stage1_2026_predictions
  )

# examine actual draft rate, average predicted probability, and ROC-AUC
stage1_2026 |>
  summarise(
    Players = n(),
    Actually_Drafted = sum(Drafted),
    Actual_Draft_Rate = mean(Drafted),
    Average_Predicted_Probability = mean(Predicted_Probability),
    ROC_AUC = as.numeric(
      pROC::auc(Drafted, Predicted_Probability)
    )
  )

# evaluate precision and recall across the thresholds
threshold_results_2026 <- data.frame(
  Threshold = c(0.30, 0.40, 0.50)
) |>
  rowwise() |>
  mutate(
    TP = sum(
      stage1_2026$Drafted == 1 &
        stage1_2026$Predicted_Probability >= Threshold
    ),
    FP = sum(
      stage1_2026$Drafted == 0 &
        stage1_2026$Predicted_Probability >= Threshold
    ),
    FN = sum(
      stage1_2026$Drafted == 1 &
        stage1_2026$Predicted_Probability < Threshold
    ),
    Precision = TP / (TP + FP),
    Recall = TP / (TP + FN)
  ) |>
  ungroup() |>
  mutate(
    Candidates = TP + FP,
    across(c(Precision, Recall), ~ round(.x, 3))
  )

threshold_results_2026

# calculate PR-AUC and ROC-AUC
pr_result_2026 <- PRROC::pr.curve(
  scores.class0 = stage1_2026$Predicted_Probability[
    stage1_2026$Drafted == 1
  ],
  scores.class1 = stage1_2026$Predicted_Probability[
    stage1_2026$Drafted == 0
  ],
  curve = FALSE
)

stage1_2026_metrics <- data.frame(
  ROC_AUC = as.numeric(
    pROC::auc(
      stage1_2026$Drafted,
      stage1_2026$Predicted_Probability
    )
  ),
  PR_AUC = pr_result_2026$auc.integral
)

stage1_2026_metrics

# 2026 drafted players data
stage2_2026 <- model_data |>
  filter(Season == 2026, Drafted == 1) |>
  mutate(
    Has_Batting = as.integer(!is.na(Name_bat)),
    Has_Pitching = as.integer(!is.na(Name_pit))
  ) |>
  select(all_of(names(stage2_data)))

# 2026 predictor matrix
stage2_2026_frame <- model.frame(
  attr(stage2_frame, "terms"),
  data = stage2_2026,
  na.action = na.pass
)

stage2_2026_x <- model.matrix(
  attr(stage2_frame, "terms"),
  data = stage2_2026_frame
)

stage2_2026_x[is.infinite(stage2_2026_x)] <- NA

# generate predictions
stage2_2026_predictions <- predict(
  stage2_final_model,
  newdata = xgb.DMatrix(data = stage2_2026_x)
)

stage2_2026 <- stage2_2026 |>
  mutate(
    Predicted_Overall_Pick = stage2_2026_predictions,
    Error = Predicted_Overall_Pick - Overall_Pick,
    Absolute_Error = abs(Error)
  )

# statistical summary of predictions
summary(stage2_2026$Predicted_Overall_Pick)

# look at a few of the predictions and their errors
stage2_2026 |>
  select(Overall_Pick, Predicted_Overall_Pick, Error) |>
  arrange(Overall_Pick) |>
  head(15)

# check error metrics
stage2_2026_metrics <- stage2_2026 |>
  summarise(
    Players = n(),
    MAE = mean(Absolute_Error),
    RMSE = sqrt(mean(Error^2)),
    Correlation = cor(Overall_Pick, Predicted_Overall_Pick)
  )

stage2_2026_metrics

# baseline error metrics using median for picks
baseline_pick_2026 <- median(stage2_y)

stage2_2026_baseline <- stage2_2026 |>
  summarise(
    Baseline_Pick = baseline_pick_2026,
    MAE = mean(abs(Overall_Pick - baseline_pick_2026)),
    RMSE = sqrt(mean((Overall_Pick - baseline_pick_2026)^2))
  )

stage2_2026_baseline

# look at performance by draft portion (early, middle, late)
stage2_2026 |>
  mutate(
    Actual_Round = ceiling(Overall_Pick / 30)
  ) |>
  group_by(Actual_Round) |>
  summarise(
    Players = n(),
    MAE = mean(Absolute_Error),
    Mean_Error = mean(Error),
    .groups = "drop"
  )

# examine feature importance of model
stage2_importance <- xgb.importance(
  model = stage2_final_model
)

# view the 15 most important predictors
head(stage2_importance, 15)

# Stage 2 tuned model experiment
# remove Season (highest feature importance of 21.6%)
stage2_x_no_season <- stage2_x[
  , colnames(stage2_x) != "Season",
  drop = FALSE
]

stage2_no_season_predictions <- list()

for (fold_name in names(stage2_folds)) {
  
  fold <- stage2_folds[[fold_name]]
  
  dtrain <- xgb.DMatrix(
    data = stage2_x_no_season[fold$train, ],
    label = stage2_y[fold$train],
    missing = NA
  )
  
  dtest <- xgb.DMatrix(
    data = stage2_x_no_season[fold$test, ],
    label = stage2_y[fold$test],
    missing = NA
  )
  
  model <- xgb.train(
    params = stage2_tuned_params,
    data = dtrain,
    nrounds = stage2_tuned_nrounds,
    verbose = 0
  )
  
  predictions <- predict(model, dtest)
  
  stage2_no_season_predictions[[fold_name]] <- data.frame(
    Season = stage2_data$Season[fold$test],
    Actual_Pick = stage2_y[fold$test],
    Predicted_Pick = predictions
  )
}

stage2_no_season_all_predictions <- do.call(
  rbind,
  stage2_no_season_predictions
)

# compare performance with and without Season as a factor across all drafted players
stage2_no_season_comparison <- data.frame(
  Model = c("Tuned Model", "Tuned Model Without Season"),
  MAE = c(
    mean(abs(stage2_tuned_all_predictions$Actual_Pick -
               stage2_tuned_all_predictions$Predicted_Pick)),
    mean(abs(stage2_no_season_all_predictions$Actual_Pick -
               stage2_no_season_all_predictions$Predicted_Pick))
  ),
  RMSE = c(
    sqrt(mean((stage2_tuned_all_predictions$Actual_Pick -
                 stage2_tuned_all_predictions$Predicted_Pick)^2)),
    sqrt(mean((stage2_no_season_all_predictions$Actual_Pick -
                 stage2_no_season_all_predictions$Predicted_Pick)^2))
  )
)

stage2_no_season_comparison

# compare performance by validation season
stage2_no_season_yearly <- stage2_no_season_all_predictions |>
  group_by(Season) |>
  summarise(
    No_Season_MAE = mean(abs(Actual_Pick - Predicted_Pick)),
    No_Season_RMSE = sqrt(mean((Actual_Pick - Predicted_Pick)^2)),
    .groups = "drop"
  )

stage2_original_yearly <- stage2_tuned_all_predictions |>
  group_by(Season) |>
  summarise(
    Original_MAE = mean(abs(Actual_Pick - Predicted_Pick)),
    Original_RMSE = sqrt(mean((Actual_Pick - Predicted_Pick)^2)),
    .groups = "drop"
  )

left_join(
  stage2_original_yearly,
  stage2_no_season_yearly,
  by = "Season"
)

#### STAGE 3 ####

# create advanced metrics (sabermetrics)

# calculate league batting context by season
league_batting <- college_batting_raw |>
  group_by(Season) |>
  summarise(
    league_PA = sum(PA, na.rm = TRUE),
    league_H = sum(H, na.rm = TRUE),
    league_2B = sum(`2B`, na.rm = TRUE),
    league_3B = sum(`3B`, na.rm = TRUE),
    league_HR = sum(HR, na.rm = TRUE),
    league_BB = sum(BB, na.rm = TRUE),
    league_HBP = sum(HBP, na.rm = TRUE),
    league_SF = sum(SF, na.rm = TRUE),
    league_AB = sum(AB, na.rm = TRUE),
    .groups = "drop"
  )

league_context <- league_batting |>
  mutate(
    league_1B = league_H - league_2B - league_3B - league_HR,
    league_wOBA = (
      0.69 * league_BB +
        0.72 * league_HBP +
        0.89 * league_1B +
        1.27 * league_2B +
        1.62 * league_3B +
        2.10 * league_HR
    ) / (league_AB + league_BB + league_HBP + league_SF)
  )

# Calculate player-level batting metrics
batting_advanced <- college_batting_raw |>
  mutate(
    player_id = str_extract(`Name-additional`, "(?<=id=).*"),
    ISO = SLG - BA,
    K_pct = SO / PA,
    BABIP = (H - HR) / (AB - SO - HR + SF),
    BB_pct = BB / PA,
    SecA = (TB - H + BB + SB - CS) / AB,
    `1B` = H - `2B` - `3B` - HR,
    wOBA = (
      0.69 * BB +
        0.72 * HBP +
        0.89 * `1B` +
        1.27 * `2B` +
        1.62 * `3B` +
        2.10 * HR
    ) / (AB + BB + HBP + SF)
  ) |>
  left_join(
    league_context |> select(Season, league_wOBA),
    by = "Season"
  ) |>
  mutate(
    wRC_plus = 100 * ((wOBA - league_wOBA) / 1.25 + 1)
  )


# Calculate player-level pitching metrics

pitching_advanced <- college_pitching_raw |>
  distinct() |>
  mutate(
    player_id = str_extract(`Name-additional`, "(?<=id=).*"),
    K_pct = SO / BF,
    BB_pct = BB / BF,
    K_BB_pct = K_pct - BB_pct,
    FIP = (13 * HR + 3 * (BB + HBP) - 2 * SO) / IP + 3.10
  )

# join advanced metrics with traditional statistics
# rename overlapping variables in batting and pitching
batting_advanced_join <- batting_advanced |>
  select(
    player_id, Season, Team,
    ISO, K_pct, BABIP, BB_pct, SecA, wOBA, wRC_plus
  ) |>
  rename(
    K_pct_bat = K_pct,
    BB_pct_bat = BB_pct
  )

pitching_advanced_join <- pitching_advanced |>
  select(
    player_id, Season, Team,
    K_pct, BB_pct, K_BB_pct, FIP
  ) |>
  rename(
    K_pct_pit = K_pct,
    BB_pct_pit = BB_pct
  )

model_data_advanced <- model_data |>
  mutate(
    player_id_bat = str_extract(
      `Name-additional_bat`,
      "(?<=id=).*"
    ),
    player_id_pit = str_extract(
      `Name-additional_pit`,
      "(?<=id=).*"
    )
  )

model_data_advanced <- model_data_advanced |>
  left_join(
    batting_advanced_join,
    by = c(
      "player_id_bat" = "player_id",
      "Season",
      "Team"
    )
  ) |>
  left_join(
    pitching_advanced_join,
    by = c(
      "player_id_pit" = "player_id",
      "Season",
      "Team"
    )
  )

# create stage 3 training data
stage3_data <- model_data_advanced |>
  filter(Season >= 2012, Season <= 2025) |>
  transmute(
    Drafted,
    Age,
    Season,
    Conference = Conference_bat,
    
    # Traditional batting statistics
    PA,
    AB,
    H_bat,
    `2B`,
    `3B`,
    HR_bat,
    RBI,
    SB,
    CS,
    BB_bat,
    SO_bat,
    BA,
    OBP,
    SLG,
    OPS,
    
    # Traditional pitching statistics
    W,
    L,
    ERA,
    G_pit,
    GS,
    SV,
    IP,
    H_pit,
    HR_pit,
    BB_pit,
    SO_pit,
    WHIP,
    H9,
    HR9,
    BB9,
    SO9,
    `SO/W`,
    
    # Advanced batting statistics
    ISO,
    K_pct_bat,
    BABIP,
    BB_pct_bat,
    SecA,
    wOBA,
    wRC_plus,
    
    # Advanced pitching statistics
    K_pct_pit,
    BB_pct_pit,
    K_BB_pct,
    FIP,
    
    # Indicators for available data
    Has_Batting = !is.na(PA),
    Has_Pitching = !is.na(IP)
  )

# create predictor matrix and outcome variable
stage3_frame <- model.frame(
  Drafted ~ . - 1,
  data = stage3_data,
  na.action = na.pass
)

stage3_x <- model.matrix(
  attr(stage3_frame, "terms"),
  data = stage3_frame
)

stage3_y <- stage3_data$Drafted

# convert infinite values (from divide by 0) and NaN values to NA
stage3_x[is.infinite(stage3_x)] <- NA
stage3_x[is.nan(stage3_x)] <- NA

# use same parameters from Stage 1 baseline model
# expanding-window validation for 2017-2025
stage3_params <- stage1_params

stage3_models <- list()
stage3_predictions <- list()

set.seed(123)

for (year in validation_years) {
  
  # Identify training and validation rows
  train_rows <- stage1_folds[[paste0("validate_", year)]]$train
  test_rows <- stage1_folds[[paste0("validate_", year)]]$test
  
  # Create training matrix
  train_matrix <- xgb.DMatrix(
    data = stage3_x[train_rows, ],
    label = stage3_y[train_rows]
  )
  
  # Create validation matrix
  test_matrix <- xgb.DMatrix(
    data = stage3_x[test_rows, ]
  )
  
  # Train model
  model <- xgb.train(
    params = stage3_params,
    data = train_matrix,
    nrounds = 100,
    verbose = 0
  )
  
  # Generate predictions
  predictions <- predict(model, test_matrix)
  
  # Save model
  stage3_models[[as.character(year)]] <- model
  
  # Save predictions
  stage3_predictions[[as.character(year)]] <- data.frame(
    Season = year,
    Actual = stage3_y[test_rows],
    Predicted_Probability = predictions
  )
}

# Combine all nine validation seasons
stage3_all_predictions <- bind_rows(stage3_predictions)

# calculate ROC-AUC and PR-AUC
stage3_metrics <- stage3_all_predictions |>
  group_by(Season) |>
  group_modify(~ {
    
    roc_result <- roc(
      response = .x$Actual,
      predictor = .x$Predicted_Probability,
      quiet = TRUE
    )
    
    pr_result <- pr.curve(
      scores.class0 = .x$Predicted_Probability[.x$Actual == 1],
      scores.class1 = .x$Predicted_Probability[.x$Actual == 0],
      curve = FALSE
    )
    
    data.frame(
      ROC_AUC = as.numeric(auc(roc_result)),
      PR_AUC = pr_result$auc.integral,
      PR_Baseline = mean(.x$Actual == 1),
      PR_AUC_Lift = pr_result$auc.integral / mean(.x$Actual == 1)
    )
  }) |>
  ungroup() |>
  mutate(
    across(where(is.numeric), ~ round(.x, 3))
  )

stage3_metrics

# calculate precision and recall at each threshold level (0.1-0.9)
stage3_threshold_metrics <- stage3_all_predictions |>
  group_by(Season) |>
  group_modify(~ {
    
    bind_rows(lapply(seq(0.1, 0.9, by = 0.1), function(threshold) {
      
      predicted <- as.integer(
        .x$Predicted_Probability >= threshold
      )
      
      tp <- sum(predicted == 1 & .x$Actual == 1)
      fp <- sum(predicted == 1 & .x$Actual == 0)
      fn <- sum(predicted == 0 & .x$Actual == 1)
      
      data.frame(
        Threshold = threshold,
        TP = tp,
        FP = fp,
        FN = fn,
        Precision = tp / (tp + fp),
        Recall = tp / (tp + fn),
        Candidates = tp + fp
      )
    }))
  }) |>
  ungroup() |>
  mutate(
    across(c(Precision, Recall), ~ round(.x, 3))
  )

stage3_threshold_summary <- stage3_threshold_metrics |>
  group_by(Threshold) |>
  summarise(
    Seasons_With_Predictions = sum(Candidates > 0),
    Avg_Precision = mean(Precision[Candidates > 0], na.rm = TRUE),
    Avg_Recall = mean(Recall),
    Avg_Candidates = mean(Candidates),
    Avg_TP = mean(TP),
    Avg_FP = mean(FP),
    .groups = "drop"
  ) |>
  mutate(
    across(where(is.numeric), ~ round(.x, 3))
  )

stage3_threshold_summary

# create weighted model (scale_pos_weight=5) like Stage 1
# this is before fine tuning parameters
stage3_weighted_params <- stage1_params
stage3_weighted_params$scale_pos_weight <- 5

stage3_weighted_models <- list()
stage3_weighted_predictions <- list()

set.seed(123)

for (year in validation_years) {
  
  train_rows <- stage1_folds[[paste0("validate_", year)]]$train
  test_rows <- stage1_folds[[paste0("validate_", year)]]$test
  
  train_matrix <- xgb.DMatrix(
    data = stage3_x[train_rows, ],
    label = stage3_y[train_rows]
  )
  
  test_matrix <- xgb.DMatrix(
    data = stage3_x[test_rows, ]
  )
  
  model <- xgb.train(
    params = stage3_weighted_params,
    data = train_matrix,
    nrounds = 100,
    verbose = 0
  )
  
  predictions <- predict(model, test_matrix)
  
  stage3_weighted_models[[as.character(year)]] <- model
  
  stage3_weighted_predictions[[as.character(year)]] <- data.frame(
    Season = year,
    Actual = stage3_y[test_rows],
    Predicted_Probability = predictions
  )
}

stage3_weighted_all_predictions <- bind_rows(
  stage3_weighted_predictions
)

# evaluate ROC-AUC and PR-AUC metrics for weighted model
stage3_weighted_metrics <- stage3_weighted_all_predictions |>
  group_by(Season) |>
  group_modify(~ {
    
    roc_result <- roc(
      response = .x$Actual,
      predictor = .x$Predicted_Probability,
      quiet = TRUE
    )
    
    pr_result <- pr.curve(
      scores.class0 = .x$Predicted_Probability[.x$Actual == 1],
      scores.class1 = .x$Predicted_Probability[.x$Actual == 0],
      curve = FALSE
    )
    
    data.frame(
      ROC_AUC = as.numeric(auc(roc_result)),
      PR_AUC = pr_result$auc.integral,
      PR_Baseline = mean(.x$Actual == 1),
      PR_AUC_Lift = pr_result$auc.integral / mean(.x$Actual == 1)
    )
  }) |>
  ungroup() |>
  mutate(
    across(where(is.numeric), ~ round(.x, 3))
  )

stage3_weighted_metrics

# apply weighted model over all threshold levels
stage3_weighted_threshold_metrics <- stage3_weighted_all_predictions |>
  group_by(Season) |>
  group_modify(~ {
    
    bind_rows(lapply(seq(0.1, 0.9, by = 0.1), function(threshold) {
      
      predicted <- as.integer(
        .x$Predicted_Probability >= threshold
      )
      
      tp <- sum(predicted == 1 & .x$Actual == 1)
      fp <- sum(predicted == 1 & .x$Actual == 0)
      fn <- sum(predicted == 0 & .x$Actual == 1)
      
      data.frame(
        Threshold = threshold,
        TP = tp,
        FP = fp,
        FN = fn,
        Precision = tp / (tp + fp),
        Recall = tp / (tp + fn),
        Candidates = tp + fp
      )
    }))
  }) |>
  ungroup() |>
  mutate(
    across(c(Precision, Recall), ~ round(.x, 3))
  )

stage3_weighted_threshold_summary <- stage3_weighted_threshold_metrics |>
  group_by(Threshold) |>
  summarise(
    Seasons_With_Predictions = sum(Candidates > 0),
    Avg_Precision = mean(Precision[Candidates > 0], na.rm = TRUE),
    Avg_Recall = mean(Recall),
    Avg_Candidates = mean(Candidates),
    Avg_TP = mean(TP),
    Avg_FP = mean(FP),
    .groups = "drop"
  ) |>
  mutate(
    across(where(is.numeric), ~ round(.x, 3))
  )

stage3_weighted_threshold_summary

# fine tune weighted model with max_depth, min_child_weight, subsample and colsample_bytree parameters
stage3_tuning_grid <- expand.grid(
  max_depth = c(2, 3, 4, 5),
  min_child_weight = c(1, 3, 5),
  subsample = c(0.8, 1.0),
  colsample_bytree = c(0.8, 1.0)
)

stage3_tuning_results <- list()

set.seed(123)

for (i in seq_len(nrow(stage3_tuning_grid))) {
  
  params <- stage3_weighted_params
  
  params$max_depth <- stage3_tuning_grid$max_depth[i]
  params$min_child_weight <- stage3_tuning_grid$min_child_weight[i]
  params$subsample <- stage3_tuning_grid$subsample[i]
  params$colsample_bytree <- stage3_tuning_grid$colsample_bytree[i]
  
  fold_results <- list()
  
  for (year in validation_years) {
    
    train_rows <- stage1_folds[[paste0("validate_", year)]]$train
    test_rows <- stage1_folds[[paste0("validate_", year)]]$test
    
    train_matrix <- xgb.DMatrix(
      data = stage3_x[train_rows, ],
      label = stage3_y[train_rows]
    )
    
    test_matrix <- xgb.DMatrix(
      data = stage3_x[test_rows, ],
      label = stage3_y[test_rows]
    )
    
    model <- xgb.train(
      params = params,
      data = train_matrix,
      nrounds = 100,
      verbose = 0
    )
    
    predictions <- predict(model, test_matrix)
    actual <- stage3_y[test_rows]
    
    pr_auc <- PRROC::pr.curve(
      scores.class0 = predictions[actual == 1],
      scores.class1 = predictions[actual == 0],
      curve = FALSE
    )$auc.integral
    
    roc_auc <- as.numeric(
      pROC::auc(pROC::roc(actual, predictions, quiet = TRUE))
    )
    
    fold_results[[as.character(year)]] <- data.frame(
      Season = year,
      PR_AUC = pr_auc,
      ROC_AUC = roc_auc
    )
  }
  
  fold_results <- bind_rows(fold_results)
  
  stage3_tuning_results[[i]] <- data.frame(
    stage3_tuning_grid[i, ],
    Avg_PR_AUC = mean(fold_results$PR_AUC),
    Avg_ROC_AUC = mean(fold_results$ROC_AUC)
  )
}

stage3_tuning_summary <- bind_rows(stage3_tuning_results) |>
  arrange(desc(Avg_PR_AUC))

# fine tune weighted model with eta and nrounds
# use tuned parameters from last round
stage3_tuned_params <- list(
  objective = "binary:logistic",
  eval_metric = "aucpr",
  max_depth = 3,
  eta = 0.10,
  min_child_weight = 3,
  subsample = 0.8,
  colsample_bytree = 0.8,
  scale_pos_weight = 5,
  seed = 123
)

stage3_learning_grid <- expand.grid(
  eta = c(0.03, 0.05, 0.10),
  nrounds = c(100, 200, 300, 500, 700)
)

stage3_learning_results <- list()

set.seed(123)

for (i in seq_len(nrow(stage3_learning_grid))) {
  
  params <- stage3_tuned_params
  params$eta <- stage3_learning_grid$eta[i]
  
  fold_results <- list()
  
  for (year in validation_years) {
    
    train_rows <- stage1_folds[[paste0("validate_", year)]]$train
    test_rows <- stage1_folds[[paste0("validate_", year)]]$test
    
    train_matrix <- xgb.DMatrix(
      data = stage3_x[train_rows, ],
      label = stage3_y[train_rows]
    )
    
    test_matrix <- xgb.DMatrix(
      data = stage3_x[test_rows, ]
    )
    
    model <- xgb.train(
      params = params,
      data = train_matrix,
      nrounds = stage3_learning_grid$nrounds[i],
      verbose = 0
    )
    
    predictions <- predict(model, test_matrix)
    actual <- stage3_y[test_rows]
    
    pr_auc <- PRROC::pr.curve(
      scores.class0 = predictions[actual == 1],
      scores.class1 = predictions[actual == 0],
      curve = FALSE
    )$auc.integral
    
    roc_auc <- as.numeric(
      pROC::auc(pROC::roc(actual, predictions, quiet = TRUE))
    )
    
    fold_results[[as.character(year)]] <- data.frame(
      Season = year,
      PR_AUC = pr_auc,
      ROC_AUC = roc_auc
    )
  }
  
  fold_results <- bind_rows(fold_results)
  
  stage3_learning_results[[i]] <- data.frame(
    stage3_learning_grid[i, ],
    Avg_PR_AUC = mean(fold_results$PR_AUC),
    Avg_ROC_AUC = mean(fold_results$ROC_AUC)
  )
}

stage3_learning_summary <- bind_rows(stage3_learning_results) |>
  arrange(desc(Avg_PR_AUC))

# set final best parameters
stage3_final_tuned_params <- list(
  objective = "binary:logistic",
  eval_metric = "aucpr",
  max_depth = 3,
  eta = 0.10,
  min_child_weight = 3,
  subsample = 0.8,
  colsample_bytree = 0.8,
  scale_pos_weight = 5,
  seed = 123
)

stage3_tuned_nrounds <- 100

# make predictions for all nine validation seasons using tuned parameters
stage3_final_tuned_models <- list()
stage3_final_tuned_predictions <- list()

set.seed(123)

for (year in validation_years) {
  
  train_rows <- stage1_folds[[paste0("validate_", year)]]$train
  test_rows <- stage1_folds[[paste0("validate_", year)]]$test
  
  train_matrix <- xgb.DMatrix(
    data = stage3_x[train_rows, ],
    label = stage3_y[train_rows]
  )
  
  test_matrix <- xgb.DMatrix(
    data = stage3_x[test_rows, ]
  )
  
  model <- xgb.train(
    params = stage3_final_tuned_params,
    data = train_matrix,
    nrounds = stage3_tuned_nrounds,
    verbose = 0
  )
  
  predictions <- predict(model, test_matrix)
  
  stage3_final_tuned_models[[as.character(year)]] <- model
  
  stage3_final_tuned_predictions[[as.character(year)]] <- data.frame(
    Season = year,
    Actual = stage3_y[test_rows],
    Predicted_Probability = predictions
  )
}

stage3_final_tuned_all_predictions <- bind_rows(
  stage3_final_tuned_predictions
)

# calculate ROC-AUC and PR-AUC metrics
stage3_final_tuned_metrics <- stage3_final_tuned_all_predictions |>
  group_by(Season) |>
  summarise(
    ROC_AUC = as.numeric(
      pROC::auc(pROC::roc(Actual, Predicted_Probability, quiet = TRUE))
    ),
    PR_AUC = PRROC::pr.curve(
      scores.class0 = Predicted_Probability[Actual == 1],
      scores.class1 = Predicted_Probability[Actual == 0],
      curve = FALSE
    )$auc.integral,
    PR_Baseline = mean(Actual),
    PR_AUC_Lift = PR_AUC / PR_Baseline,
    .groups = "drop"
  )

stage3_final_tuned_metrics

# run final tuned model over all nine validation seasons across 0.1-0.9 thresholds
stage3_final_tuned_threshold_results <- map_dfr(
  seq(0.1, 0.9, by = 0.1),
  function(threshold) {
    
    stage3_final_tuned_all_predictions |>
      group_by(Season) |>
      summarise(
        TP = sum(Predicted_Probability >= threshold & Actual == 1),
        FP = sum(Predicted_Probability >= threshold & Actual == 0),
        FN = sum(Predicted_Probability < threshold & Actual == 1),
        Precision = TP / (TP + FP),
        Recall = TP / (TP + FN),
        Candidates = TP + FP,
        .groups = "drop"
      ) |>
      summarise(
        Threshold = threshold,
        Avg_Precision = mean(Precision, na.rm = TRUE),
        Avg_Recall = mean(Recall, na.rm = TRUE),
        Avg_Candidates = mean(Candidates, na.rm = TRUE),
        Avg_TP = mean(TP, na.rm = TRUE),
        Avg_FP = mean(FP, na.rm = TRUE)
      )
  }
)

stage3_final_tuned_threshold_results

#### STAGE 4 ####

stage4_data <- model_data_advanced |>
  filter(
    Season >= 2012,
    Season <= 2025,
    Drafted == 1
  ) |>
  select(
    Overall_Pick,
    Age,
    Season,
    Conference = Conference_bat,
    
    # Traditional batting statistics
    PA, AB, H_bat, `2B`, `3B`, HR_bat, RBI, SB, CS,
    BB_bat, SO_bat, BA, OBP, SLG, OPS,
    
    # Traditional pitching statistics
    W, L, ERA, G_pit, GS, SV, IP, H_pit, HR_pit,
    BB_pit, SO_pit, WHIP, H9, HR9, BB9, SO9, `SO/W`,
    
    # Advanced batting statistics
    ISO, K_pct_bat, BABIP, BB_pct_bat, SecA, wOBA, wRC_plus,
    
    # Advanced pitching statistics
    K_pct_pit, BB_pct_pit, K_BB_pct, FIP) |>
    
    # Player participation indicators
    mutate(Has_Batting = !is.na(PA),
    Has_Pitching = !is.na(IP)
  )

# create predictor matrix
stage4_frame <- model.frame(
  Overall_Pick ~ . - 1,
  data = stage4_data,
  na.action = na.pass
)

stage4_x <- model.matrix(
  attr(stage4_frame, "terms"),
  data = stage4_frame
)

stage4_y <- stage4_data$Overall_Pick

stage4_x[is.nan(stage4_x)] <- NA
stage4_x[is.infinite(stage4_x)] <- NA

# start with parameters used in initial Stage 2 model
stage4_params <- stage2_params

# create predictions
stage4_models <- list()
stage4_predictions <- list()

set.seed(123)

for (year in validation_years) {
  
  train_rows <- stage2_folds[[paste0("validate_", year)]]$train
  test_rows <- stage2_folds[[paste0("validate_", year)]]$test
  
  train_matrix <- xgb.DMatrix(
    data = stage4_x[train_rows, ],
    label = stage4_y[train_rows]
  )
  
  test_matrix <- xgb.DMatrix(
    data = stage4_x[test_rows, ]
  )
  
  model <- xgb.train(
    params = stage4_params,
    data = train_matrix,
    nrounds = 100,
    verbose = 0
  )
  
  predictions <- predict(model, test_matrix)
  
  stage4_models[[as.character(year)]] <- model
  
  stage4_predictions[[as.character(year)]] <- data.frame(
    Season = year,
    Actual_Pick = stage4_y[test_rows],
    Predicted_Pick = predictions
  )
}

stage4_all_predictions <- bind_rows(stage4_predictions)

# examine error metrics for each season
stage4_all_predictions |>
  group_by(Season) |>
  summarise(
    Players = n(),
    MAE = mean(abs(Actual_Pick - Predicted_Pick)),
    RMSE = sqrt(mean((Actual_Pick - Predicted_Pick)^2)),
    Correlation = cor(Actual_Pick, Predicted_Pick)
  )

# examine average error metrics across all nine validation seasons
stage4_all_predictions |>
  summarise(
    Players = n(),
    MAE = mean(abs(Actual_Pick - Predicted_Pick)),
    RMSE = sqrt(mean((Actual_Pick - Predicted_Pick)^2)),
    Correlation = cor(Actual_Pick, Predicted_Pick)
  )

# fine tune max_depth, min_child_weight, subsample, and colsample_bytree
stage4_grid <- expand.grid(
  max_depth = c(2, 3, 4, 5),
  min_child_weight = c(1, 3, 5),
  subsample = c(0.7, 0.8, 1.0),
  colsample_bytree = c(0.7, 0.8, 1.0),
  seed = 123
)

stage4_tuning_results <- list()

set.seed(123)

for (i in seq_len(nrow(stage4_grid))) {
  
  params <- stage4_params
  
  params$max_depth <- stage4_grid$max_depth[i]
  params$min_child_weight <- stage4_grid$min_child_weight[i]
  params$subsample <- stage4_grid$subsample[i]
  params$colsample_bytree <- stage4_grid$colsample_bytree[i]
  
  season_predictions <- list()
  
  for (year in validation_years) {
    
    train_rows <- stage2_folds[[paste0("validate_", year)]]$train
    test_rows <- stage2_folds[[paste0("validate_", year)]]$test
    
    train_matrix <- xgb.DMatrix(
      data = stage4_x[train_rows, ],
      label = stage4_y[train_rows]
    )
    
    test_matrix <- xgb.DMatrix(
      data = stage4_x[test_rows, ]
    )
    
    model <- xgb.train(
      params = params,
      data = train_matrix,
      nrounds = 100,
      verbose = 0
    )
    
    predictions <- predict(model, test_matrix)
    
    season_predictions[[as.character(year)]] <- data.frame(
      Actual_Pick = stage4_y[test_rows],
      Predicted_Pick = predictions
    )
  }
  
  all_predictions <- bind_rows(season_predictions)
  
  stage4_tuning_results[[i]] <- data.frame(
    max_depth = stage4_grid$max_depth[i],
    min_child_weight = stage4_grid$min_child_weight[i],
    subsample = stage4_grid$subsample[i],
    colsample_bytree = stage4_grid$colsample_bytree[i],
    Avg_MAE = mean(abs(
      all_predictions$Actual_Pick -
        all_predictions$Predicted_Pick
    )),
    Avg_RMSE = sqrt(mean(
      (all_predictions$Actual_Pick -
         all_predictions$Predicted_Pick)^2
    ))
  )
}

stage4_tuning_results <- bind_rows(stage4_tuning_results) |>
  arrange(Avg_MAE, Avg_RMSE)

# fine tune eta and nrounds
stage4_eta_grid <- expand.grid(
  eta = c(0.03, 0.05, 0.10),
  nrounds = c(100, 200, 300, 500, 700)
)

stage4_eta_results <- list()

for (i in 1:nrow(stage4_eta_grid)) {
  
  current_params <- list(
    objective = "reg:squarederror",
    eval_metric = "rmse",
    max_depth = 3,
    eta = stage4_eta_grid$eta[i],
    min_child_weight = 1,
    subsample = 0.8,
    colsample_bytree = 0.8,
    seed = 123
  )
  
  fold_predictions <- list()
  
  for (fold_name in names(stage2_folds)) {
    
    fold <- stage2_folds[[fold_name]]
    
    dtrain <- xgb.DMatrix(
      data = stage4_x[fold$train, ],
      label = stage4_y[fold$train],
      missing = NA
    )
    
    dtest <- xgb.DMatrix(
      data = stage4_x[fold$test, ],
      label = stage4_y[fold$test],
      missing = NA
    )
    
    model <- xgb.train(
      params = current_params,
      data = dtrain,
      nrounds = stage4_eta_grid$nrounds[i],
      verbose = 0
    )
    
    predictions <- predict(model, dtest)
    
    fold_predictions[[fold_name]] <- data.frame(
      Actual = stage4_y[fold$test],
      Predicted = predictions
    )
  }
  
  all_predictions <- do.call(rbind, fold_predictions)
  
  stage4_eta_results[[i]] <- data.frame(
    eta = stage4_eta_grid$eta[i],
    nrounds = stage4_eta_grid$nrounds[i],
    MAE = mean(abs(all_predictions$Predicted - all_predictions$Actual)),
    RMSE = sqrt(mean((all_predictions$Predicted - all_predictions$Actual)^2))
  )
}

stage4_eta_results_table <- do.call(rbind, stage4_eta_results) |>
  arrange(MAE)

stage4_eta_results_table

# calculate predictions with tuned parameters
stage4_tuned_params <- list(
  objective = "reg:squarederror",
  eval_metric = "rmse",
  max_depth = 3,
  eta = 0.05,
  min_child_weight = 1,
  subsample = 0.8,
  colsample_bytree = 0.8,
  seed = 123
)

stage4_tuned_nrounds <- 200

stage4_tuned_models <- list()
stage4_tuned_predictions <- list()

for (fold_name in names(stage2_folds)) {
  
  fold <- stage2_folds[[fold_name]]
  
  dtrain <- xgb.DMatrix(
    data = stage4_x[fold$train, ],
    label = stage4_y[fold$train],
    missing = NA
  )
  
  dtest <- xgb.DMatrix(
    data = stage4_x[fold$test, ],
    missing = NA
  )
  
  model <- xgb.train(
    params = stage4_tuned_params,
    data = dtrain,
    nrounds = stage4_tuned_nrounds,
    verbose = 0
  )
  
  predictions <- predict(model, dtest)
  
  season <- as.integer(sub("validate_", "", fold_name))
  
  stage4_tuned_models[[fold_name]] <- model
  
  stage4_tuned_predictions[[fold_name]] <- data.frame(
    Season = season,
    Actual_Pick = stage4_y[fold$test],
    Predicted_Pick = predictions
  )
}

stage4_tuned_all_predictions <- bind_rows(stage4_tuned_predictions)

# calculate error metrics for each season
stage4_tuned_season_metrics <- stage4_tuned_all_predictions |>
  group_by(Season) |>
  summarise(
    Players = n(),
    MAE = mean(abs(Actual_Pick - Predicted_Pick)),
    RMSE = sqrt(mean((Actual_Pick - Predicted_Pick)^2)),
    Correlation = cor(Actual_Pick, Predicted_Pick),
    .groups = "drop"
  )

stage4_tuned_season_metrics

# compare tuned model to initial Stage 4 model
stage4_baseline_season_metrics <- stage4_all_predictions |>
  group_by(Season) |>
  summarise(
    Players = n(),
    Baseline_MAE = mean(abs(Actual_Pick - Predicted_Pick)),
    Baseline_RMSE = sqrt(mean((Actual_Pick - Predicted_Pick)^2)),
    .groups = "drop"
  )

# calculate errors by draft portion (early, middle, late)
# Get total number of selections in each draft year
draft_year_lengths <- draft_results |>
  mutate(Year = as.integer(Year)) |>
  count(Year, name = "Total_Picks")

# Combine baseline and tuned predictions
stage4_portion_details <- stage4_all_predictions |>
  select(Season, Actual_Pick, Baseline_Predicted = Predicted_Pick) |>
  inner_join(
    stage4_tuned_all_predictions |>
      select(Season, Actual_Pick, Tuned_Predicted = Predicted_Pick),
    by = c("Season", "Actual_Pick")
  ) |>
  left_join(
    draft_year_lengths,
    by = c("Season" = "Year")
  ) |>
  mutate(
    Draft_Percentile = Actual_Pick / Total_Picks,
    Draft_Portion = case_when(
      Draft_Percentile <= 1/3 ~ "Early",
      Draft_Percentile <= 2/3 ~ "Middle",
      TRUE ~ "Late"
    ),
    Baseline_Error = Baseline_Predicted - Actual_Pick,
    Tuned_Error = Tuned_Predicted - Actual_Pick
  )

# Calculate metrics by draft portion
stage4_portion_changes <- stage4_portion_details |>
  group_by(Draft_Portion) |>
  summarise(
    Players = n(),
    MAE_Change = mean(abs(Baseline_Error)) - mean(abs(Tuned_Error)),
    RMSE_Change = sqrt(mean(Baseline_Error^2)) -
      sqrt(mean(Tuned_Error^2)),
    Mean_Error_Change = mean(Baseline_Error) - mean(Tuned_Error),
    .groups = "drop"
  ) |>
  mutate(
    across(where(is.numeric), ~ round(.x, 2))
  ) |>
  arrange(factor(Draft_Portion, levels = c("Early", "Middle", "Late")))

stage4_portion_changes

# compare tuned Stage 2 model and tuned Stage 4 model error metrics by draft portion
stage2_stage4_portion_details <- stage2_tuned_all_predictions |>
  select(Season, Actual_Pick, Stage2_Predicted = Predicted_Pick) |>
  inner_join(
    stage4_tuned_all_predictions |>
      select(Season, Actual_Pick, Stage4_Predicted = Predicted_Pick),
    by = c("Season", "Actual_Pick")
  ) |>
  left_join(
    draft_year_lengths,
    by = c("Season" = "Year")
  ) |>
  mutate(
    Draft_Percentile = Actual_Pick / Total_Picks,
    Draft_Portion = case_when(
      Draft_Percentile <= 1/3 ~ "Early",
      Draft_Percentile <= 2/3 ~ "Middle",
      TRUE ~ "Late"
    ),
    Stage2_Error = Stage2_Predicted - Actual_Pick,
    Stage4_Error = Stage4_Predicted - Actual_Pick
  )

# Calculate changes by draft portion
stage2_stage4_portion_changes <- stage2_stage4_portion_details |>
  group_by(Draft_Portion) |>
  summarise(
    Players = n(),
    MAE_Change = mean(abs(Stage2_Error)) - mean(abs(Stage4_Error)),
    RMSE_Change = sqrt(mean(Stage2_Error^2)) -
      sqrt(mean(Stage4_Error^2)),
    Mean_Error_Change = mean(Stage2_Error) - mean(Stage4_Error),
    .groups = "drop"
  ) |>
  mutate(
    across(where(is.numeric), ~ round(.x, 2))
  ) |>
  arrange(factor(Draft_Portion, levels = c("Early", "Middle", "Late")))

stage2_stage4_portion_changes

#### STAGES 3 AND 4 TESTING ####

# train final Stage 3 model on 2012-2025 data
stage3_final_model <- xgb.train(
  params = stage3_final_tuned_params,
  data = xgb.DMatrix(
    data = stage3_x,
    label = stage3_y
  ),
  nrounds = stage3_tuned_nrounds,
  verbose = 0
)

# train final Stage 4 model on 2012-2025 data
stage4_final_model <- xgb.train(
  params = stage4_tuned_params,
  data = xgb.DMatrix(
    data = stage4_x,
    label = stage4_y
  ),
  nrounds = stage4_tuned_nrounds,
  verbose = 0
)

# create Stage 3 2026 dataset
stage3_2026 <- model_data_advanced |>
  filter(
    Season == 2026
  ) |>
  select(
    Drafted,
    Age,
    Season,
    Conference = Conference_bat,
    # Traditional batting
    PA, AB, H_bat, `2B`, `3B`, HR_bat, RBI, SB, CS,
    BB_bat, SO_bat, BA, OBP, SLG, OPS,
    # Traditional pitching
    W, L, ERA, G_pit, GS, SV, IP, H_pit, HR_pit,
    BB_pit, SO_pit, WHIP, H9, HR9, BB9, SO9, `SO/W`,
    # Advanced batting
    ISO, K_pct_bat, BABIP, BB_pct_bat, SecA, wOBA, wRC_plus,
    # Advanced pitching
    K_pct_pit, BB_pct_pit, K_BB_pct, FIP) |>
    mutate(Has_Batting = !is.na(PA),
    Has_Pitching = !is.na(IP)
  )

# create predictor matrix
stage3_2026_frame <- model.frame(
  Drafted ~ . - 1,
  data = stage3_2026,
  na.action = na.pass
)

stage3_2026_x <- model.matrix(
  attr(stage3_2026_frame, "terms"),
  data = stage3_2026_frame
)

stage3_2026_y <- stage3_2026$Drafted

# Convert NaN and Inf (from divide by 0) to NA
stage3_2026_x[is.nan(stage3_2026_x)] <- NA
stage3_2026_x[is.infinite(stage3_2026_x)] <- NA


# Make predictions on 2026 data
stage3_2026_matrix <- xgb.DMatrix(
  data = stage3_2026_x,
  missing = NA
)

stage3_2026_predictions <- predict(
  stage3_final_model,
  stage3_2026_matrix
)

stage3_2026 <- stage3_2026 |>
  mutate(
    Predicted_Probability = stage3_2026_predictions
  )

# examine actual draft rate, average predicted probability, and ROC-AUC
stage3_2026 |>
  summarise(
    Players = n(),
    Actually_Drafted = sum(Drafted),
    Actual_Draft_Rate = mean(Drafted),
    Average_Predicted_Probability = mean(Predicted_Probability),
    ROC_AUC = as.numeric(
      pROC::auc(Drafted, Predicted_Probability)
    )
  )

stage3_threshold_results_2026 <- data.frame(
  Threshold = c(0.30, 0.40, 0.50)
) |>
  rowwise() |>
  mutate(
    TP = sum(
      stage3_2026$Drafted == 1 &
        stage3_2026$Predicted_Probability >= Threshold
    ),
    FP = sum(
      stage3_2026$Drafted == 0 &
        stage3_2026$Predicted_Probability >= Threshold
    ),
    FN = sum(
      stage3_2026$Drafted == 1 &
        stage3_2026$Predicted_Probability < Threshold
    ),
    Precision = TP / (TP + FP),
    Recall = TP / (TP + FN)
  ) |>
  ungroup() |>
  mutate(
    Candidates = TP + FP,
    across(c(Precision, Recall), ~ round(.x, 3))
  )

stage3_threshold_results_2026

stage3_pr_result_2026 <- PRROC::pr.curve(
  scores.class0 = stage3_2026$Predicted_Probability[
    stage3_2026$Drafted == 1
  ],
  scores.class1 = stage3_2026$Predicted_Probability[
    stage3_2026$Drafted == 0
  ],
  curve = FALSE
)

stage3_2026_metrics <- data.frame(
  ROC_AUC = as.numeric(
    pROC::auc(
      stage3_2026$Drafted,
      stage3_2026$Predicted_Probability
    )
  ),
  PR_AUC = stage3_pr_result_2026$auc.integral
)

stage3_2026_metrics


# create Stage 4 2026 dataset
# 2026 drafted players data
stage4_2026 <- model_data_advanced |>
  filter(
    Season == 2026,
    Drafted == 1
  ) |>
  select(
    Overall_Pick,
    Age,
    Season,
    Conference = Conference_bat,
    
    # Traditional batting statistics
    PA, AB, H_bat, `2B`, `3B`, HR_bat, RBI, SB, CS,
    BB_bat, SO_bat, BA, OBP, SLG, OPS,
    
    # Traditional pitching statistics
    W, L, ERA, G_pit, GS, SV, IP, H_pit, HR_pit,
    BB_pit, SO_pit, WHIP, H9, HR9, BB9, SO9, `SO/W`,
    
    # Advanced batting statistics
    ISO, K_pct_bat, BABIP, BB_pct_bat, SecA, wOBA, wRC_plus,
    
    # Advanced pitching statistics
    K_pct_pit, BB_pct_pit, K_BB_pct, FIP
  ) |>
  mutate(
    Has_Batting = !is.na(PA),
    Has_Pitching = !is.na(IP)
  )

# create predictor matrix
stage4_2026_frame <- model.frame(
  attr(stage4_frame, "terms"),
  data = stage4_2026,
  na.action = na.pass
)

stage4_2026_x <- model.matrix(
  attr(stage4_frame, "terms"),
  data = stage4_2026_frame
)

stage4_2026_x[is.infinite(stage4_2026_x)] <- NA
stage4_2026_x[is.nan(stage4_2026_x)] <- NA

# generate predictions
stage4_2026_predictions <- predict(
  stage4_final_model,
  newdata = xgb.DMatrix(data = stage4_2026_x)
)

stage4_2026 <- stage4_2026 |>
  mutate(
    Predicted_Overall_Pick = stage4_2026_predictions,
    Error = Predicted_Overall_Pick - Overall_Pick,
    Absolute_Error = abs(Error)
  )

# examine errors metrics
stage4_2026_metrics <- stage4_2026 |>
  summarise(
    Players = n(),
    MAE = mean(Absolute_Error),
    RMSE = sqrt(mean(Error^2)),
    Correlation = cor(Overall_Pick, Predicted_Overall_Pick)
  )

stage4_2026_metrics

# compare to baseline metrics
baseline_pick_2026 <- median(stage4_y)

stage4_2026_baseline <- stage4_2026 |>
  summarise(
    Baseline_Pick = baseline_pick_2026,
    MAE = mean(abs(Overall_Pick - baseline_pick_2026)),
    RMSE = sqrt(mean((Overall_Pick - baseline_pick_2026)^2))
  )

stage4_2026_baseline

# view error metrics by season
stage4_2026 |>
  mutate(
    Actual_Round = ceiling(Overall_Pick / 30)
  ) |>
  group_by(Actual_Round) |>
  summarise(
    Players = n(),
    MAE = mean(Absolute_Error),
    RMSE = sqrt(mean(Error^2)),
    Mean_Error = mean(Error),
    .groups = "drop"
  )
