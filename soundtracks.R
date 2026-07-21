# ==============================================================================
# Soundtracks: a small, self-contained data-analysis exercise in R
# ------------------------------------------------------------------------------
# This script builds a tiny "movie soundtracks" dataset inline (no external
# files needed) and walks through the everyday tidyverse workflow: wrangling
# with dplyr, summarizing groups, and plotting with ggplot2.
#
# It is written in the same heavily-commented, learn-by-reading style as the
# other key_learnings_*.R notes in this repo, so you can run it top to bottom
# and see each idea in action.
#
# To run:  source("soundtracks.R")   (or step through it line by line)
# ==============================================================================

# The tidyverse bundles dplyr (data wrangling) and ggplot2 (plots).
# If it is not installed yet, run once:  install.packages("tidyverse")
library(tidyverse)

# ------------------------------------------------------------------------------
# 1. Build the dataset
# ------------------------------------------------------------------------------
# We create a data frame (a tibble) with one row per film soundtrack.
# tibble() is the tidyverse's tidy version of data.frame().
soundtracks <- tibble(
  title    = c("A Space Odyssey", "The Good, the Bad and the Ugly",
               "Star Wars", "Jaws", "Blade Runner", "The Lion King",
               "Interstellar", "Amelie", "Inception", "La La Land",
               "The Social Network", "Drive", "Whiplash", "Dune"),
  composer = c("Various", "Ennio Morricone", "John Williams", "John Williams",
               "Vangelis", "Hans Zimmer", "Hans Zimmer", "Yann Tiersen",
               "Hans Zimmer", "Justin Hurwitz", "Trent Reznor", "Cliff Martinez",
               "Justin Hurwitz", "Hans Zimmer"),
  year     = c(1968, 1966, 1977, 1975, 1982, 1994, 2014, 2001,
               2010, 2016, 2010, 2011, 2014, 2021),
  genre    = c("Sci-Fi", "Western", "Sci-Fi", "Thriller", "Sci-Fi", "Animation",
               "Sci-Fi", "Drama", "Sci-Fi", "Musical", "Drama", "Thriller",
               "Drama", "Sci-Fi"),
  minutes  = c(46, 32, 74, 51, 57, 49, 71, 55, 62, 78, 65, 40, 34, 81),
  rating   = c(9.1, 9.4, 9.5, 8.6, 9.0, 8.9, 9.2, 8.7, 8.8, 8.5, 8.4, 8.2,
               8.6, 8.8)  # a made-up 0-10 "listenability" score
)

# Peek at the data. glimpse() is a compact, column-oriented preview.
glimpse(soundtracks)

# ------------------------------------------------------------------------------
# 2. Filter, sort, and select with dplyr
# ------------------------------------------------------------------------------
# The pipe operator |> (or %>%) feeds the result on the left into the next
# function on the right, so pipelines read like a sentence.

# Which soundtracks are rated at least 9.0, best first?
top_rated <- soundtracks |>
  filter(rating >= 9.0) |>       # keep only the highly-rated rows
  arrange(desc(rating)) |>       # sort high-to-low
  select(title, composer, rating) # keep just the columns we care about
print(top_rated)

# Add a derived column with mutate(): runtime in hours, rounded.
soundtracks <- soundtracks |>
  mutate(hours = round(minutes / 60, 2))

# ------------------------------------------------------------------------------
# 3. Group and summarize
# ------------------------------------------------------------------------------
# A classic split-apply-combine: for each genre, compute summary statistics.
by_genre <- soundtracks |>
  group_by(genre) |>
  summarize(
    n           = n(),                 # number of soundtracks in the genre
    avg_rating  = mean(rating),        # mean listenability score
    avg_minutes = mean(minutes),
    .groups     = "drop"
  ) |>
  arrange(desc(avg_rating))
print(by_genre)

# Who are the most prolific composers in this collection?
by_composer <- soundtracks |>
  count(composer, sort = TRUE, name = "soundtracks")
print(by_composer)

# ------------------------------------------------------------------------------
# 4. A quick base-R detour: mean() on a logical vector = a proportion
# ------------------------------------------------------------------------------
# Applying mean() to TRUE/FALSE values gives the fraction that are TRUE.
# This mirrors the probability trick used in the other notes in this repo.
prop_scifi <- mean(soundtracks$genre == "Sci-Fi")
cat(sprintf("Proportion of Sci-Fi soundtracks: %.2f\n", prop_scifi))

# ------------------------------------------------------------------------------
# 5. Visualize with ggplot2
# ------------------------------------------------------------------------------
# ggplot builds a plot in layers: data + aesthetic mapping + geometry.

# 5a. Rating vs. release year, coloured by genre.
p_scatter <- soundtracks |>
  ggplot(aes(x = year, y = rating, colour = genre)) +
  geom_point(size = 3, alpha = 0.85) +
  labs(
    title = "Soundtrack rating over time",
    x = "Release year", y = "Listenability (0-10)", colour = "Genre"
  ) +
  theme_minimal()

# 5b. Average rating per genre as a bar chart.
p_bars <- by_genre |>
  ggplot(aes(x = reorder(genre, avg_rating), y = avg_rating, fill = genre)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +                         # horizontal bars are easier to read
  labs(title = "Average rating by genre", x = NULL, y = "Average rating") +
  theme_minimal()

# When run interactively, print() draws the plots to the graphics device.
print(p_scatter)
print(p_bars)

# ------------------------------------------------------------------------------
# 6. Wrap-up
# ------------------------------------------------------------------------------
cat("\nDone! Objects created: soundtracks, top_rated, by_genre, by_composer.\n")
cat("Try:  arrange(soundtracks, desc(minutes))  to see the longest scores.\n")
