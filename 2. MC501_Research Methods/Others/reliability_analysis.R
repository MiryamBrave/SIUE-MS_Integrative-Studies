
# Load packages
library(tidyverse)

# Import the coding data
data <- read_csv(
  file.choose(),
  col_types = cols(.default = col_character())
)

# Keep eligible videos only
eligible_data <- data %>%
  filter(eligible == "Yes")

# Function to calculate agreement and Krippendorff's alpha
calculate_reliability <- function(data, p1_col, p2_col, variable_name) {

  p1 <- trimws(data[[p1_col]])
  p2 <- trimws(data[[p2_col]])

  # Standardize capitalization for controversy
  if (variable_name == "Controversy") {
    p1 <- tolower(p1)
    p2 <- tolower(p2)
  }

  # Standardize spacing between club names
  if (variable_name == "Featured Club") {
    p1 <- gsub("\\s*;\\s*", "; ", p1)
    p2 <- gsub("\\s*;\\s*", "; ", p2)
  }

  # Remove missing entries
  valid <- !is.na(p1) & !is.na(p2) & p1 != "" & p2 != ""
  p1 <- p1[valid]
  p2 <- p2[valid]

  # Calculate percentage agreement
  agreement <- mean(p1 == p2) * 100

  # Convert category labels to numeric codes
  categories <- unique(c(p1, p2))

  ratings <- data.frame(p1, p2) %>%
    mutate(across(everything(), ~ match(.x, categories))) %>%
    as.matrix() %>%
    t()

  # Calculate Krippendorff's alpha
  alpha <- irr::kripp.alpha(ratings, method = "nominal")

  # Return results
  data.frame(
    Variable = variable_name,
    Items = length(p1),
    Agreement = round(agreement, 2),
    Krippendorff_alpha = round(alpha$value, 3)
  )
}

# Calculate reliability for each categorical variable
results <- bind_rows(
  calculate_reliability(eligible_data, "programming_type_p1",
                        "programming_type_p2", "Programming Type"),

  calculate_reliability(eligible_data, "topic_performance_p1",
                        "topic_performance_p2", "Performance"),

  calculate_reliability(eligible_data, "topic_tactics_p1",
                        "topic_tactics_p2", "Tactics"),

  calculate_reliability(eligible_data, "topic_controversy_p1",
                        "topic_controversy_p2", "Controversy"),

  calculate_reliability(eligible_data, "featured_club_p1",
                        "featured_club_p2", "Featured Club")
)

# Display results
print(results)
