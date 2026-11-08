library(tidyverse)
set.seed(2026)

# 1 — Building the stream of words 

words <- list(
  c("tu", "pi", "ro"),
  c("go", "la", "bu"),
  c("bi", "da", "ku"),
  c("pa", "do", "ti")
)

n_words <- 180
word_ids <- integer(n_words)
word_ids[1] <- sample(1:4, 1)
for (i in 2:n_words) {
  options <- setdiff(1:4, word_ids[i - 1])
  word_ids[i] <- sample(options, 1)
}

stream <- unlist(words[word_ids])
length(stream)
head(stream, 12)

# 2 — Line up every pair of adjacent syllables

pairs <- tibble(
  first = stream[-length(stream)],
  second = stream[-1]
)

pairs <- pairs |> 
  mutate(
    gap = row_number(),
    true_boundary = gap %% 3 == 0
  )

#3 — Compute the transitional probabilities

tp_table <- pairs |>
  count(first, second) |> 
  group_by(first) |> 
  mutate(tp = n / sum(n)) |> 
  ungroup()

print(tp_table)

#4 — Attach the TP to every gap and compare the two kinds of gap

pairs <- pairs |> 
  left_join(tp_table, by = c("first", "second"))

pairs |> 
  group_by(true_boundary) |> 
  summarize(
    mean_tp = mean(tp),
    min_to = min(tp),
    max_tp = max(tp),
    n = n()
  )

#5 — Look at it

pairs |> 
  filter(gap <= 30) |> 
  ggplot(aes(x = gap, y = tp)) +
  geom_line() +
  geom_point(aes(color = true_boundary), size = 3) +
  labs(
    x = "Gap between syllables",
    y = "Transitional probability",
    color = "Real boundary"
  )

#6 — Place boundaries

pairs <- pairs |> 
  mutate(
    dip = tp < lag(tp) & tp < lead(tp),
    dip = coalesce(dip, FALSE)
  )

#7 — Score the learner

# Accuracy
mean(pairs$dip == pairs$true_boundary)

# Hit rate (recall): of the real boundaries, what share did the learner find?
mean(pairs$dip[pairs$true_boundary])

# Precision: of the boundaries the learner placed, what share were real?
mean(pairs$true_boundary[pairs$dip])

#8 — Adding noise

all_syllables <- unlist(words)

run_learner <- function(n_words = 180, noise = 0) {
  # 1. stream
  word_ids <- integer(n_words)
  word_ids[1] <- sample(1:4, 1)
  for (i in 2:n_words) {
    word_ids[i] <- sample(setdiff(1:4, word_ids[i - 1]), 1)
  }
  stream <- unlist(words[word_ids])
  
  # 2. mishearing
  misheard <- runif(length(stream)) < noise
  stream[misheard] <- sample(all_syllables, sum(misheard), replace = TRUE)
  
  # 3. pairs, TPs, dips
  pairs <- tibble(first = stream[-length(stream)], second = stream[-1]) |>
    mutate(gap = row_number(), true_boundary = gap %% 3 == 0) |>
    add_count(first, second, name = "n_pair") |>
    add_count(first, name = "n_first") |>
    mutate(tp = n_pair / n_first,
           dip = coalesce(tp < lag(tp) & tp < lead(tp), FALSE))
  
  # 4. scores
  c(accuracy  = mean(pairs$dip == pairs$true_boundary),
    hit_rate  = mean(pairs$dip[pairs$true_boundary]),
    precision = mean(pairs$true_boundary[pairs$dip]))
}

#9 — Running the learner

run_learner()         
run_learner(noise = 0.1)

hits <- replicate(100, run_learner(noise = 0.1)["hit_rate"])
summary(hits)






