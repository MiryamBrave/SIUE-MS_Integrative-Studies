# ---- Load the tidyverse, the course package, and the course data ----
# Load both packages once, at the top of the script.
library(tidyverse)
library(v2v)

# Print big numbers in full (20000000, not 2e+07) for the rest of this session. Very small
# p-values still print the usual way (< 2e-16), so test results look like the course pages.
options(scipen = 10)

# The course corpus: one row per chat message, and one row per stream snapshot.
# These lines print nothing.
chat <- twitch_chat()
streams <- twitch_streams()

# Look at every column of each: its name, its type, and its first values.
glimpse(chat)
glimpse(streams)
# ---- Add a new column: mutate() ----
# Add message_length, the number of characters in each message. Changes chat; prints nothing.
chat <- chat %>%
  mutate(message_length = str_length(message))

# Check the new column beside the one it came from, in the first three rows.
chat %>%
  select(message, message_length) %>%
  slice_head(n = 3)
# ---- Count the rows in each group: count() ----
# One row per value of channel, largest first. The n column adds up to the rows in chat.
chat %>%
  count(channel, sort = TRUE)
