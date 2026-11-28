library(tidyverse)

set.seed(28)
n <- 300
V <- c(mention = 0, the = 0)
alpha <- 0.1

definite <- rep(c(1, 0), n / 2)
p_mention <- if_else(definite == 1, 0.8, 0.1)
mention <- rbinom(n, 1, p_mention)
the <- definite
nouns <- tibble(definite, mention, the)
nouns |> group_by(definite) |> summarise(mean(mention), n = n())

phase1 <- nouns |> 
  mutate(the = 0, w_mention = NA_real_, w_the = NA_real_)
phase2 <- nouns |> 
  mutate(w_mention = NA_real_, w_the = NA_real_)

for (t in 1:n) {
  m <- phase1$mention[t]
  th <- phase1$the[t]
  lam <- phase1$definite[t]
  prediction <- V["mention"] * m + V["the"] * th
  error <- lam - prediction
  V["mention"] <- V["mention"] + alpha * error * m
  V["the"] <- V["the"] + alpha * error * th
  phase1$w_mention[t] <- V["mention"]
  phase1$w_the[t] <- V["the"]
}

for (t in 1:n) {
  m <- phase2$mention[t]
  th <- phase2$the[t]
  lam <- phase2$definite[t]
  prediction <- V["mention"] * m + V["the"] * th
  error <- lam - prediction
  V["mention"] <- V["mention"] + alpha * error * m
  V["the"] <- V["the"] + alpha * error * th
  phase2$w_mention[t] <- V["mention"]
  phase2$w_the[t] <- V["the"]
}

tail(phase1)
tail(phase2)

V <- c(mention = 0, the = 0)
phase1_ctrl <- nouns |> 
  mutate(w_mention = NA_real_, w_the = NA_real_)
phase2_ctrl <- nouns |> 
  mutate(w_mention = NA_real_, w_the = NA_real_)


for (t in 1:n) {
  m <- phase1_ctrl$mention[t]
  th <- phase1_ctrl$the[t]
  lam <- phase1_ctrl$definite[t]
  prediction <- V["mention"] * m + V["the"] * th
  error <- lam - prediction
  V["mention"] <- V["mention"] + alpha * error * m
  V["the"] <- V["the"] + alpha * error * th
  phase1_ctrl$w_mention[t] <- V["mention"]
  phase1_ctrl$w_the[t] <- V["the"]
}

for (t in 1:n) {
  m <- phase2_ctrl$mention[t]
  th <- phase2_ctrl$the[t]
  lam <- phase2_ctrl$definite[t]
  prediction <- V["mention"] * m + V["the"] * th
  error <- lam - prediction
  V["mention"] <- V["mention"] + alpha * error * m
  V["the"] <- V["the"] + alpha * error * th
  phase2_ctrl$w_mention[t] <- V["mention"]
  phase2_ctrl$w_the[t] <- V["the"]
}

tail(phase1_ctrl)
tail(phase2_ctrl)

p2_ru <- phase2 |> 
  mutate(noun = 1:n, l1 = "no articles")
p2_ctrl <- phase2_ctrl |> 
  mutate(noun = 1:n, l1 = "has articles")

both <- bind_rows(p2_ru, p2_ctrl) |> 
  mutate(l1 = factor(l1, levels = c("no articles", "has articles")))

ggplot(
  both,
  aes(x = noun, y = w_the, color = l1)
) +
  geom_line()

ggsave("model3_w_the.png")
















