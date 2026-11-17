library(tidyverse)
# V_B will end up close to 0 in the blocking run, V_A has already used up the error
# V_A and V_B will end up at 0.5 in the control run

alpha <- 0.3 # learning rate
lambda <- 1 # outcome value when the outcome occurs
tr_per_phase <- 20 # trials in each phase

V <- c(A = 0, B = 0) # associative strength of cue A and cue B

trials <- tibble(
  trial = 1:(2 * tr_per_phase),
  phase = rep(c(1, 2), each = tr_per_phase),
  A = numeric(2 * tr_per_phase),
  B = numeric(2 * tr_per_phase)
)

for (t in 1:tr_per_phase) {
  prediction <- V["A"]
  error <- lambda - prediction
  V["A"] <- V["A"] + alpha * error
  trials$A[t] <- V["A"]
  trials$B[t] <- V["B"]
}

for (t in (tr_per_phase + 1):(2 * tr_per_phase)) {
  prediction <- V["A"] + V["B"]
  error <- lambda - prediction
  V["A"] <- V["A"] + alpha * error
  V["B"] <- V["B"] + alpha * error
  trials$A[t] <- V["A"]
  trials$B[t] <- V["B"]
}

trials_long <- trials |> 
  pivot_longer(
    cols = c("A", "B"),
    names_to = "cue",
    values_to = "V"
  )

ggplot(trials_long, aes(x = trial, y = V, color = cue)) +
  geom_line() +
  geom_vline(xintercept = tr_per_phase + 0.5, color = "black") +
  labs(
    title = "Blocking of cue B by cue A",
    x = "Trials",
    y = "Associative strength"
  ) 

V <- c(A = 0, B = 0)
control <- tibble(
  trial = (tr_per_phase + 1):(2 * tr_per_phase),
  A = numeric(tr_per_phase),
  B = numeric(tr_per_phase)
)

for (t in 1:tr_per_phase) {
  prediction <- V["A"] + V["B"]
  error <- lambda - prediction
  V["A"] <- V["A"] + alpha * error
  V["B"] <- V["B"] + alpha * error
  control$A[t] <- V["A"]
  control$B[t] <- V["B"]
}
control[1:20, ]

together <- bind_rows(blocking = trials, control = control, .id = "run")
together_long <- together |> 
  pivot_longer(
    cols = c("A", "B"),
    names_to = "cue", 
    values_to = "V"
  )

ggplot(together_long, aes(x = trial, y = V, color = cue)) +
  geom_line() +
  geom_vline(xintercept = tr_per_phase + 0.5, color = "grey") +
  labs(title = "Blocking and Control",
       x = "Trial",
       y = "Associative strength"
      ) +
  facet_wrap(~ run)

trials$B[40]
control$B[20]
